import {execFile} from 'node:child_process';
import {createHash} from 'node:crypto';
import {createReadStream} from 'node:fs';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {promisify} from 'node:util';

const run = promisify(execFile);
const utf8 = new TextDecoder('utf-8', {fatal: true});
const commitId = /^[a-f0-9]{40}$/u;

function portablePart(part) {
  if (!part || /[\0-\x1f<>:"/\\|?*]|[. ]$/u.test(part) ||
      /^(?:\.git|(?:con|prn|aux|nul|conin\$|conout\$|com[0-9¹²³]|lpt[0-9¹²³]) *(?:\..*)?)$/iu.test(part))
    throw Error('Invalid portable Git dependency path component ' + JSON.stringify(part));
  return part;
}

export function projectDirectory(value) {
  if (typeof value !== 'string' || value.startsWith('/')) throw Error('Invalid project directory ' + value);
  if (value === '') return '';
  return value.replace(/\/$/u, '').split('/').filter(part => part !== '.').map(portablePart).join('/');
}

function inferUrl(name) {
  const [group, repo] = name.split('/');
  const hosts = [
    [/^(?:io|com)\.github\.(.+)$/u, 'github.com'],
    [/^(?:io|com)\.gitlab\.(.+)$/u, 'gitlab.com'],
    [/^(?:io|org)\.bitbucket\.(.+)$/u, 'bitbucket.org'],
    [/^(?:org|page)\.codeberg\.(.+)$/u, 'codeberg.org']
  ];
  for (const [pattern, host] of hosts) {
    const org = pattern.exec(group)?.[1];
    if (org) return 'https://' + host + '/' + org + '/' + repo + '.git';
  }
  const org = /^(?:io|com)\.beanstalkapp\.(.+)$/u.exec(group)?.[1];
  if (org) return 'https://' + org + '.git.beanstalkapp.com/' + repo + '.git';
  if (group.startsWith('ht.sr.')) return 'https://git.sr.ht/~' + group.slice(6) + '/' + repo;
  throw Error('Cannot infer :git/url for ' + name);
}

function repository(value) {
  if (typeof value !== 'string' || /[\0-\x20\x7f\\?#]|%(?:[01][a-f0-9]|7f)/iu.test(value))
    throw Error('Invalid :git/url');
  if (/^(?:\w[\w.-]*@)?\w[\w.-]+:[\w.~/-]+$/u.test(value) &&
      !/^(?:file|https?|ssh):/iu.test(value) && !value.includes('://')) return value;
  if (!URL.canParse(value)) throw Error('Invalid :git/url');
  const url = new URL(value);
  if (/^file:\/\/(?:localhost)?\//iu.test(value) && !url.hostname) {
    const file = fileURLToPath(url);
    if (!/[\0-\x1f]/u.test(file) && !file.startsWith('\\\\') && !file.startsWith('//'))
      return pathToFileURL(file).href;
  }
  if (/^(?:https|ssh):\/\//iu.test(value) && !url.password &&
      (!url.username || (url.protocol === 'ssh:' && /^\w[\w.-]*$/u.test(url.username))) &&
      url.hostname && !/^(?:-|%)/u.test(url.hostname) && url.pathname.length > 1)
    return url.href;
  throw Error('Expected an HTTPS, SSH or local file URL for :git/url');
}

function coordinate({name, url, sha, tag, root}) {
  if (typeof name !== 'string' || !/^[\w][\w.-]*\/[\w][\w.-]*$/u.test(name))
    throw Error('Expected a group/library name for Git dependency ' + name);
  if (tag != null && (typeof tag !== 'string' || tag.startsWith('-') || tag.endsWith('.') ||
      /[\0-\x20\x7f~^:?*\[\\]|\.\.|@\{/u.test(tag) ||
      tag.split('/').some(part => !part || part.startsWith('.') || part.endsWith('.lock'))))
    throw Error('Invalid :git/tag for ' + name);
  if (typeof sha !== 'string' || !/^[a-f0-9]{1,40}$/iu.test(sha) || (tag == null && sha.length !== 40))
    throw Error('Expected a full :git/sha or a SHA prefix with :git/tag for ' + name);
  return {name, url: repository(url ?? inferUrl(name)), sha: sha.toLowerCase(), tag, root: projectDirectory(root ?? '')};
}

async function stat(file) {
  try { return await fs.lstat(file); }
  catch (error) { if (error.code !== 'ENOENT') throw error; }
}

async function directory(dir, create = false) {
  if (create) {
    try { await fs.mkdir(dir); }
    catch (error) { if (error.code !== 'EEXIST') throw error; }
  }
  if (!(await stat(dir))?.isDirectory()) throw Error('Expected a Git dependency directory at ' + dir);
  return dir;
}

// Keep Git's repository, index and hooks out of the sources we package.
// Inherit configured transports for fetch only. Never invoke checkout filters
// from a user's Git configuration while materializing a dependency.
async function git(execute, cwd, ...args) {
  const env = {...process.env}, fetching = args[0] === 'fetch';
  for (const name of Object.keys(env))
    if (/^GIT_(?:DIR|WORK_TREE|COMMON_DIR|INDEX_FILE|OBJECT_DIRECTORY|ALTERNATE_OBJECT_DIRECTORIES|ALLOW_PROTOCOL|TERMINAL_PROMPT)$/iu.test(name) ||
        (!fetching && /^GIT_CONFIG/iu.test(name)))
      delete env[name];
  // Git recognizes /dev/null on every host. Git for Windows rejects Node's os.devNull.
  if (!fetching) Object.assign(env, {GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null'});
  env.GIT_ALLOW_PROTOCOL = fetching && args.at(-2).startsWith('file:') ? 'file' : 'https:ssh';
  env.GIT_TERMINAL_PROMPT = '0';
  const command = process.platform === 'win32' ? 'git.exe' : 'git';
  try {
    const {stdout} = await execute(command,
      ['-c', 'core.longpaths=true', '-c', 'core.protectNTFS=true', '-c', 'core.autocrlf=false', ...args],
      {cwd, env, shell: false, windowsHide: true, encoding: 'buffer', maxBuffer: Infinity});
    return utf8.decode(stdout);
  } catch (error) {
    if (error.code === 'ENOENT') throw Error('Git dependencies require ' + command + ' on PATH.');
    throw error;
  }
}

async function checkout(temp, {url, sha, tag}, execute) {
  const invoke = (...args) => git(execute, temp, ...args);
  await invoke('init', '--quiet', '--template=', '.');
  await invoke('fetch', '--quiet', '--no-tags', '--no-recurse-submodules', '--depth=1', '--',
    url, tag == null ? sha : 'refs/tags/' + tag);
  const commit = (await invoke('rev-parse', '--verify', 'FETCH_HEAD^{commit}')).trim();
  if (!commitId.test(commit) || !commit.startsWith(sha))
    throw Error('Fetched commit ' + commit + ' does not match pinned :git/sha ' + sha);
  const files = await invoke('ls-tree', '-r', '-t', '-z', commit);
  const seen = new Set();
  for (const entry of files.split('\0')) {
    if (!entry) continue;
    const file = entry.slice(entry.indexOf('\t') + 1);
    if (!/^(?:100(?:644|755) blob|040000 tree) /u.test(entry))
      throw Error('Unsupported Git link or submodule in dependency at ' + file);
    file.split('/').forEach(portablePart);
    const folded = file.normalize().toLowerCase();
    if (seen.has(folded)) throw Error('Case-insensitive Git dependency path collision at ' + file);
    seen.add(folded);
  }
  const tree = await directory(path.join(temp, 'tree'), true);
  await invoke('--work-tree=' + tree, 'checkout', '--quiet', '--detach', commit);
  return {tree, commit};
}

// The cache is usable without Git. Check both file contents and paths on
// reuse, including files added after a successful preparation.
async function digest(dir) {
  await directory(dir);
  const hash = createHash('sha256');
  for (const name of (await fs.readdir(dir)).sort()) {
    const file = path.join(dir, portablePart(name));
    const info = await fs.lstat(file);
    hash.update(name + '\0');
    if (info.isDirectory()) hash.update('d' + await digest(file));
    else if (info.isFile()) {
      const contents = createHash('sha256');
      for await (const chunk of createReadStream(file)) contents.update(chunk);
      hash.update('f' + contents.digest('hex'));
    } else throw Error('Unexpected Git dependency file type at ' + file);
  }
  return hash.digest('hex');
}

async function prepare(cache, sources, dep, key, {update = false, execute = run}) {
  const record = path.join(cache, key + '.json');
  const info = await stat(record);
  if (info && !info.isFile()) throw Error('Invalid Git cache record ' + record);
  if (!update && info) {
    const {commit, checksum} = JSON.parse(await fs.readFile(record, 'utf8'));
    if (typeof commit !== 'string' || !commitId.test(commit) || !commit.startsWith(dep.sha))
      throw Error('Invalid cached commit for ' + dep.name);
    const dir = path.join(sources, commit);
    if (await stat(dir)) {
      if (await digest(dir) !== checksum) throw Error('Modified Git dependency at ' + dir);
      return commit;
    }
  }
  const temp = await fs.mkdtemp(path.join(cache, 'work-'));
  try {
    const {tree, commit} = await checkout(temp, dep, execute);
    const checksum = await digest(tree);
    const destination = path.join(sources, commit);
    if (await stat(destination)) {
      if (await digest(destination) !== checksum) throw Error('Modified Git dependency at ' + destination);
    } else await fs.rename(tree, destination);
    const next = path.join(temp, 'record.json');
    await fs.writeFile(next, JSON.stringify({commit, checksum}));
    await fs.rename(next, record);
    return commit;
  } finally { await fs.rm(temp, {recursive: true, force: true}); }
}

export async function prepareGitDependencies(root, project, readManifest, options = {}) {
  const pending = project.git.map(coordinate);
  if (!pending.length) return [];
  const deps = await directory(path.join(await fs.realpath(root), 'deps'), true);
  const cache = await directory(path.join(deps, '.git-cache'), true);
  const sources = await directory(path.join(deps, 'git'), true);
  const commits = new Map(), libraries = new Map(), projects = new Map();
  for (const dep of pending) {
    const key = createHash('sha256').update(JSON.stringify([dep.url, dep.sha, dep.tag])).digest('hex');
    if (!commits.has(key)) commits.set(key, await prepare(cache, sources, dep, key, options));
    const commit = commits.get(key);
    const relative = path.posix.join('deps/git', commit, dep.root);
    if (libraries.has(dep.name) && libraries.get(dep.name) !== relative)
      throw Error('Conflicting Git dependencies for ' + dep.name);
    libraries.set(dep.name, relative);
    if (projects.has(relative)) continue;
    const dir = await directory(path.join(root, relative));
    const file = path.join(dir, 'deps.edn');
    const manifest = readManifest(await stat(file) ? utf8.decode(await fs.readFile(file)) : null);
    projects.set(relative, {root: relative, project: manifest});
    for (const child of manifest.git) pending.push(coordinate(child));
  }
  return [...projects.values()];
}
