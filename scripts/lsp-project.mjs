import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {excluded, moduleLocation, projectFiles} from '../repl/project.mjs';

export function nodeProject(directory, extensions) {
  const base = path.resolve(directory ?? '.');
  // Terminal guest paths are absolute on the native drive, unless
  // --directory mounts the project itself at /.
  const mount = directory === undefined ? path.parse(base).root : base;
  // Only a mounted UNC path can authorize a nonempty file URI host.
  const host = pathToFileURL(mount).host;
  const identity = file => process.platform === 'win32' ? file.toLowerCase() : file;
  function local(uri) {
    try {
      const url = new URL(uri);
      if (url.protocol !== 'file:' || url.search || url.hash || url.host !== host) return;
      const file = path.resolve(fileURLToPath(url));
      if (file.includes('\0') || file === path.parse(file).root) return;
      // Canonicalize aliases of any editor buffer on the mounted drive.
      // Project-relative names are still resolved against base.
      const relative = path.relative(mount, file);
      if (path.isAbsolute(relative) || relative.split(path.sep).some(s => s === '..' || excluded.has(s))) return;
      return file;
    } catch {return;}
  }
  function key(uri) {
    const file = local(uri);
    if (file) return pathToFileURL(identity(file)).href;
  }
  // Editor filenames are native paths. A leading slash is never a
  // request to prepend --directory to the editor's absolute name.
  function sourcePath(name) {
    if (typeof name !== 'string' || !name || name.includes('\0')) return;
    if (process.platform !== 'win32' && (name.includes('\\') || /^[a-z]:/iu.test(name))) return;
    if (process.platform === 'win32' && /^[a-z]:[^\\/]/iu.test(name)) return;
    const file = local(name.startsWith('file:') ? name : pathToFileURL(path.resolve(base, name)));
    if (file) return '/' + path.relative(mount, file).split(path.sep).join('/');
  }
  async function safe(file) {
    // Revalidate the physical location before descending or reading.
    // Accept a configured mount which is itself reached through a link.
    const expected = path.join(await fs.realpath(base), path.relative(base, file));
    return identity(await fs.realpath(file)) === identity(expected);
  }
  const io = {
    async read(name) {
      const file = path.join(base, name);
      try {
        if (await safe(file) && (await fs.lstat(file)).isFile()) return await fs.readFile(file);
      } catch (error) {
        // A regular file in place of a directory also means this
        // candidate is absent. Continue probing later source paths.
        if (error.code !== 'ENOENT' && error.code !== 'ENOTDIR') throw error;
      }
    },
    uri: name => pathToFileURL(path.join(base, name)).href,
    async text(name) {
      const bytes = await io.read(name);
      if (bytes) return decoder.decode(bytes);
    },
    async list(name) {
      const dir = path.join(base, name);
      try {
        if (await safe(dir)) return (await fs.readdir(dir, {withFileTypes: true}))
          .filter(entry => entry.isFile()).map(entry => entry.name);
      } catch (error) {if (error.code !== 'ENOENT' && error.code !== 'ENOTDIR') throw error;}
      return [];
    }
  };
  const decoder = new TextDecoder('utf-8', {fatal: true});
  function uri(file) {
    if (!file.startsWith('/') || file.includes('\\') || file.split('/').includes('..')) return;
    const url = pathToFileURL(path.resolve(mount, '.' + file)).href;
    if (key(url)) return url;
  }
  return {key, uri, sourcePath, ...projectFiles(io, extensions), module: (...args) => moduleLocation(io, ...args)};
}
