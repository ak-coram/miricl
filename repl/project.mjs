export const excluded = new Set(['.git', '.hg', '.svn', '.bzr', '_darcs', '.git-cache', 'node_modules']);

export function browserProject(session, prefix, extensions, files = []) {
  const base = new URL(prefix);
  if (!base.pathname.endsWith('/') || base.search || base.hash || base.protocol !== 'file:' ||
      base.pathname === '/') throw Error('Expected a file URI prefix for the browser project.');
  const fs = session.dev?.filesystem;
  const mounted = new Set(files.map(file => file.replace(/^\//u, '')));
  const decode = new TextDecoder('utf-8', {fatal: true});
  // Editors can vary the drive letter and percent escape case. Keep
  // the rest of the path exact and return URIs in the mount's spelling.
  function pathname(url) {
    const path = url.pathname.replace(/%[0-9a-f]{2}/giu, escape => escape.toUpperCase());
    return url.host ? path : path.replace(/^\/([a-z])(?::|%3a)(?=\/|$)/iu,
      (_, letter) => '/' + letter.toUpperCase() + ':');
  }
  const root = pathname(base), drive = !base.host && /^\/[A-Z]:\//u.test(root);
  function nameOf(uri) {
    try {
      const url = new URL(uri);
      if (url.protocol !== 'file:' || url.host !== base.host || url.search || url.hash) return;
      const file = pathname(url);
      if (file === root.slice(0, -1)) return '';
      if (!file.startsWith(root)) return;
      const path = file.slice(root.length).replace(/\/$/u, '');
      if (!path) return '';
      const segments = path.split('/').map(decodeURIComponent);
      if (segments.some(s => !s || s === '.' || s === '..' || /[\\/\0]/u.test(s) || excluded.has(s))) return;
      return segments.join('/');
    } catch { return; }
  }
  function uriOf(name) {return base.href + name.split('/').map(encodeURIComponent).join('/');}
  function sourcePath(name) {
    if (typeof name !== 'string' || !name || name.includes('\0')) return;
    // Only the configured editor prefix can identify an absolute path
    // inside this mount. Keep literal #, % and ? in filenames intact.
    let uri = name;
    if (!name.startsWith('file:')) {
      if (drive || base.host) name = name.replaceAll('\\', '/');
      if (/^[a-z]:\//iu.test(name)) {
        if (!drive) return;
        name = '/' + name;
      }
      const unc = name.startsWith('//');
      if (name.includes('\\') || (unc && !base.host)) return;
      uri = (unc ? 'file:' : name.startsWith('/') ? 'file://' : base.href) +
        name.split('/').map(part => encodeURIComponent(part).replace(/%3A/gu, ':')).join('/');
    }
    const file = nameOf(uri);
    if (file) return '/' + file;
  }
  function source(name) {return extensions.some(ext => name.toLowerCase().endsWith(ext));}
  const targets = new Map();
  async function bytes(name) {
    if (!fs && !mounted.has(name)) return;
    // Local guest writes take precedence over a fresh read of the dev tree.
    const {vm, javascript} = session;
    const [start, length] = vm['filesystem-local-data'](javascript.makeText('/' + name));
    if (start >= 0) return new Uint8Array(vm.memory.buffer, start, length).slice();
    return fs?.fetch('read', name);
  }
  async function read(uri) {
    const name = targets.get(uri) ?? nameOf(uri);
    if (!name || (!source(name) && !targets.has(uri))) throw Error('Source outside browser project.');
    const data = await bytes(name);
    if (!data) throw Error('Source no longer available.');
    return decode.decode(data);
  }
  const io = {
    read: bytes,
    uri: uriOf,
    async text(name) {
      const data = await bytes(name);
      if (data) return decode.decode(data);
    },
    async list(dir) {
      const listing = await fs?.list(dir, undefined, new Map());
      const result = new Set(listing?.filter(([, directory]) => !directory).map(([name]) => name));
      const prefix = dir ? dir + '/' : '';
      for (const name of mounted)
        if (name.startsWith(prefix) && !name.slice(prefix.length).includes('/')) result.add(name.slice(prefix.length));
      return [...result];
    }
  };
  return {...projectFiles(io, extensions), read, sourcePath, async module(...args) {
    const location = await moduleLocation(io, ...args);
    if (location) targets.set(location.uri, decodeURIComponent(location.uri.slice(base.href.length)));
    return location;
  }, uri(file) {
    if (!file.startsWith('/')) return;
    const url = uriOf(file.slice(1));
    if (nameOf(url) === file.slice(1)) return url;
  }, key(uri) {
    const name = nameOf(uri);
    if (name !== undefined) return uriOf(name);
  }};
}

// Resolve the source selected at preparation time, including conditional
// exports and package subpaths. Treat the development index as data only.
function safeRelative(name) {
  return typeof name === 'string' && !/[\\:\0]/u.test(name) &&
    name.split('/').every(part => part && part !== '.' && part !== '..' && (part === 'node_modules' || !excluded.has(part)));
}

function position(text, index, encoding) {
  if (!Number.isSafeInteger(index) || index < 0 || index > text.length) throw Error('Invalid source position.');
  const lines = text.slice(0, index).split(/\r\n?|\n/u), last = lines.at(-1);
  const character = encoding === 'utf-32' ? [...last].length :
    encoding === 'utf-8' ? new TextEncoder().encode(last).length : last.length;
  return {line: lines.length - 1, character};
}

export async function moduleLocation(io, specifier, system, member, encoding) {
  let result;
  for (const file of await io.list('deps')) {
    if (!/^[\w@.+~-]+-sources\.json$/u.test(file)) continue;
    try {
      const index = JSON.parse(await io.text('deps/' + file));
      if (system && index.system !== system) continue;
      for (const [name, path, hidden, exports, digest] of index.modules) {
        if (specifier !== name || (!system && hidden) || !safeRelative(path) ||
            !/\.[cm]?[jt]sx?$/iu.test(path)) continue;
        const bytes = await io.read(path);
        if (!bytes) continue;
        const uri = io.uri(path);
        if (result && result.uri !== uri) return null;
        let start = {line: 0, character: 0}, end = start;
        const span = member && exports?.find(row => row[0] === member);
        if (span && digest) {
          const hash = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes));
          if (Array.from(hash, b => b.toString(16).padStart(2, '0')).join('') === digest) {
            const text = new TextDecoder('utf-8', {fatal: true}).decode(bytes);
            start = position(text, span[1], encoding);
            end = position(text, span[2], encoding);
          }
        }
        result = {uri, range: {start, end}};
      }
    } catch { /* Missing or stale development metadata. */ }
  }
  return result ?? null;
}

// Only probe a specific filename requested by the language frontend.
// Resolving an editor buffer URI never grants access to the filesystem.
export function projectFiles(io, extensions) {
  function relative(name) {
    if (typeof name !== 'string' || name.startsWith('/')) return;
    const path = name.split('/').filter(part => part && part !== '.').join('/');
    if (safeRelative(path) && !path.split('/').includes('node_modules')) return path;
  }
  return {
    sourceUri(name) {
      const file = relative(name);
      if (file && extensions.some(ext => file.endsWith(ext))) return io.uri(file);
    },
    text(name) {
      const file = relative(name);
      if (file) return io.text(file);
    }
  };
}
