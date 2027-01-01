// Ordinary reads use the mounted CL filesystem. Editor saves need an
// exclusive create or a checked replacement, neither provided by OPEN.
import fs from 'node:fs/promises';
import {accessSync, closeSync, existsSync, fstatSync, lstatSync, opendirSync, openSync, readFileSync,
  readlinkSync, realpathSync, statSync, statfsSync, unlinkSync} from 'node:fs';
import path from 'node:path';
import {HostFilesystem} from '../scripts/host-filesystem.mjs';

// Node treats negative numeric timestamps as "now". Date preserves the
// sign, with millisecond precision for times before the Unix epoch.
const fileTime = seconds => seconds < 0 ? new Date(seconds * 1000) : seconds;
const lockId = info => [info.dev, info.ino, info.ctimeNs].join(':');

async function isNullDevice(info) {
  if (!info.isCharacterDevice()) return false;
  const empty = await fs.stat('/dev/null', {bigint: true});
  return empty.isCharacterDevice() && info.rdev === empty.rdev;
}

function sameDevice(info, current) {
  return current.isCharacterDevice() && info.dev === current.dev && info.ino === current.ino &&
    info.rdev === current.rdev;
}

// Node has no pathconf(_PC_CASE_SENSITIVE). On macOS, compare a changed
// spelling of an existing entry without creating a test file or following
// a differently named symlink. Two hard links would be ambiguous.
function checkSpelling(directory, name) {
  const other = name.replace(/[a-zA-Z]/u, c => c === c.toUpperCase() ? c.toLowerCase() : c.toUpperCase());
  if (other === name) return;
  const entry = lstatSync(path.join(directory, name), {bigint: true});
  if (!entry.isDirectory() && entry.nlink > 1n) return;
  const alias = lstatSync(path.join(directory, other), {bigint: true, throwIfNoEntry: false});
  return entry.dev === alias?.dev && entry.ino === alias.ino;
}

class EditorFilesystem extends HostFilesystem {
  checked(resolved) {
    const relative = path.relative(this.root, resolved);
    if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative))
      throw Object.assign(Error('File is outside the selected directory.'), {code: 'EACCES'});
    return resolved;
  }

  async canonical(filename) {
    return this.checked(await fs.realpath(filename));
  }

  processDirectory(name) {
    // The child can change files without yielding the current Lisp thread.
    this.refresh();
    return this.checked(realpathSync(this.resolve(name)));
  }

  caseInsensitive(name) {
    if (process.platform !== 'darwin') return process.platform === 'win32';
    try {
      let file = this.resolve(name);
      while (file !== this.root && !existsSync(file)) file = path.dirname(file);
      file = this.checked(realpathSync(file));
      const parent = path.dirname(file);
      if (file !== this.root && statSync(parent).dev === statSync(file).dev) {
        const answer = checkSpelling(parent, path.basename(file));
        if (answer !== undefined) return answer;
        file = parent;
      }
      // At a mount point the parent may have different lookup rules.
      const dir = opendirSync(file);
      try {
        for (let entry; (entry = dir.readSync());) {
          const answer = checkSpelling(file, entry.name);
          if (answer !== undefined) return answer;
        }
      } finally {dir.closeSync();}
    } catch { /* An inconclusive macOS test means case-sensitive. */ }
    return false;
  }

  access(name, mode, kind) {
    try {
      const file = this.checked(realpathSync(this.resolve(name)));
      if (kind === 'file') return statSync(file).isFile();
      if (kind === 'directory' && !statSync(file).isDirectory()) return false;
      // Windows ACLs are not reflected in the POSIX execute bit.
      if (process.platform === 'win32' && (mode & 1) && statSync(file).isDirectory())
        opendirSync(file).closeSync();
      accessSync(file, (mode & 1 ? fs.constants.X_OK : 0) |
        (mode & 2 ? fs.constants.W_OK : 0) | (mode & 4 ? fs.constants.R_OK : 0));
      return true;
    } catch {return false;}
  }

  accessibleDirectory(name) {return this.access(name, 1, 'directory');}
  regular(name) {return this.access(name, 0, 'file');}
  // Inspect the entry itself, including dangling links. Resolve and
  // check its parent so an intermediate link cannot escape the mount.
  entry(name) {
    const file = this.resolve(name);
    if (file !== this.root) this.checked(realpathSync(path.dirname(file)));
    return file;
  }
  attributes(name, follow) {
    try {
      return follow ? statSync(this.checked(realpathSync(this.resolve(name))), {bigint: true})
        : lstatSync(this.entry(name), {bigint: true});
    } catch {return null;}
  }
  fileSystemInfo(name) {
    try {return statfsSync(this.checked(realpathSync(this.resolve(name))), {bigint: true});}
    catch {return null;}
  }
  symlink(name) {
    try {
      const target = readlinkSync(this.entry(name)).split(path.sep).join('/');
      const root = this.root.split(path.sep).join('/').replace(/\/$/u, '');
      if (root && target === root) return '/';
      return root && target.startsWith(root + '/') ? target.slice(root.length) : target;
    }
    catch {return null;}
  }

  // Lock links contain owner text. Never resolve it as a path or open
  // a device or pipe in place of a regular lock file.
  lockEntry(name, removeId, removeData) {
    try {
      const requested = this.resolve(name);
      if (requested === this.root) throw Error('Expected a lock file.');
      const parent = this.checked(realpathSync(path.dirname(requested)));
      const file = this.checkEntry(path.join(parent, path.basename(requested)), name);
      const info = lstatSync(file, {bigint: true});
      const id = lockId(info);
      let bytes;
      if (info.isSymbolicLink()) bytes = readlinkSync(file, {encoding: 'buffer'});
      else if (info.isFile()) {
        const {O_RDONLY, O_NOFOLLOW = 0, O_NONBLOCK = 0} = fs.constants;
        const fd = openSync(file, O_RDONLY | O_NOFOLLOW | O_NONBLOCK);
        try {
          const current = fstatSync(fd, {bigint: true});
          if (!current.isFile() || lockId(current) !== id) throw Error('Lock file changed.');
          bytes = readFileSync(fd);
        } finally {closeSync(fd);}
      } else throw Error('Expected a lock file.');
      const data = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true}).decode(bytes);
      if (removeId === undefined) return {id, data};
      // Do not yield to another editor task between rechecking the
      // actual directory entry and removing this session's lock.
      if (removeId === id && removeData === data && lockId(lstatSync(file, {bigint: true})) === id) {
        unlinkSync(file);
        this.refresh();
      }
    } catch (error) {
      if (!['ENOENT', 'ENOTDIR'].includes(error.code)) throw error;
    }
    return null;
  }

  readLock(name) {return this.lockEntry(name);}
  removeLock(name, id, data) {this.lockEntry(name, id, data);}

  async stat(name) {
    // HostFilesystem.operation also calls stat before reading bytes.
    if (this.root !== path.parse(this.root).root) {
      try {await this.canonical(this.resolve(name));}
      catch (error) {
        // A link with an inaccessible target cannot be read. Let the
        // directory service continue listing its accessible siblings.
        if (['ENOENT', 'ENOTDIR', 'EACCES', 'ELOOP'].includes(error.code)) return null;
        throw error;
      }
    }
    return super.stat(name);
  }

  // The mounted filesystem caches whole regular files. Devices instead
  // need a fresh descriptor and a byte count independent of stat.size.
  async readDevice(name, end) {
    const file = await this.canonical(this.resolve(name));
    const info = await fs.stat(file, {bigint: true});
    if (!info.isCharacterDevice()) throw Error('Not a character device.');
    if (end === -1) {
      // Only the null device is known to return immediate EOF.
      if (!(await isNullDevice(info)))
        throw Error('Reading a character device requires an end offset.');
      end = 0;
    }
    if (!Number.isSafeInteger(end) || end < 0) throw RangeError('Invalid device read size.');
    const {O_RDONLY, O_NOFOLLOW = 0, O_NOCTTY = 0, O_NONBLOCK = 0} = fs.constants;
    const input = await fs.open(file, O_RDONLY | O_NOFOLLOW | O_NOCTTY | O_NONBLOCK);
    try {
      const current = await input.stat({bigint: true});
      if (!sameDevice(info, current))
        throw Error('Device changed before reading.');
      const parts = [];
      let total = 0;
      while (total < end) {
        const chunk = Buffer.allocUnsafe(Math.min(end - total, Number(current.blksize)));
        const {bytesRead} = await input.read(chunk);
        if (!bytesRead) break;
        parts.push(chunk.subarray(0, bytesRead));
        total += bytesRead;
      }
      return Buffer.concat(parts, total);
    } finally {await input.close();}
  }

  async list(name) {
    if (this.root !== path.parse(this.root).root && !(await this.stat(name))) return null;
    // Unlike the CL file loader, directory-files needs the link itself
    // even when its target is absent or inaccessible. Only completion's
    // directory flag depends on the target.
    try {
      const entries = await fs.readdir(this.resolve(name), {withFileTypes: true});
      return entries.map(entry => [entry.name, entry.isSymbolicLink()
        ? Boolean(this.attributes(path.posix.join(name, entry.name), true)?.isDirectory())
        : entry.isDirectory()]);
    } catch (error) {
      if (['ENOENT', 'ENOTDIR'].includes(error.code)) return null;
      throw error;
    }
  }

  defaultFileModes() {
    return 0o777 & ~process.umask();
  }

  async writablePath(name, replace) {
    const requested = this.resolve(name);
    if (requested === this.root) throw Error('Cannot replace the selected directory.');
    // Resolve only the parent when creating an entry. The final component
    // must be new, including when a dangling symlink occupies that name.
    const file = replace ? await this.canonical(requested)
      : path.join(await this.canonical(path.dirname(requested)), path.basename(requested));
    return this.checkEntry(file, name);
  }

  checkEntry(file, name) {
    const top = path.relative(this.root, file).split(path.sep, 1)[0];
    if (top === '.mirimacs' || (top.toLowerCase() === '.mirimacs' && this.caseInsensitive(name)))
      throw Error('Reserved editor library.');
    return file;
  }

  async makeDirectory(name, modes) {
    await fs.mkdir(await this.writablePath(name, false), {mode: modes & 0o777});
    this.refresh();
  }

  async metadataPath(name, nofollow) {
    const file = await this.writablePath(name, !nofollow);
    if (file === this.root) throw Error('Cannot change the selected directory.');
    const info = await fs.lstat(file);
    if (!info.isFile() && !info.isDirectory() && !(nofollow && info.isSymbolicLink()))
      throw Error('Not a regular file or directory.');
    return {file, link: info.isSymbolicLink()};
  }

  async setFileModes(name, mode, nofollow) {
    const {file, link} = await this.metadataPath(name, nofollow);
    if (link) {
      if (process.platform !== 'darwin') throw Error('Cannot change symbolic link permissions.');
      await fs.lchmod(file, mode & 0o7777);
    } else {
      // chmod also works when the owner cannot open the file for reading.
      await fs.chmod(file, mode & 0o7777);
    }
    this.refresh();
  }

  async setFileTimes(name, stamp, nofollow) {
    const {file, link} = await this.metadataPath(name, nofollow);
    const time = fileTime(stamp);
    if (link) await fs.lutimes(file, time, time);
    else await fs.utimes(file, time, time);
    this.refresh();
  }

  // Only resolve the parent. Deletion and rename act on the directory
  // entry itself, even when it is a link to a different file.
  async deleteFile(name, directory) {
    const file = await this.writablePath(name, false);
    if (directory) await fs.rmdir(file);
    else await fs.unlink(file);
    this.refresh();
  }

  async renameFile(name, destination, replace) {
    const source = await this.writablePath(name, false);
    const target = await this.writablePath(destination, false);
    // writablePath strips trailing separators. A directory spelling
    // must not rename a regular file or a link to a directory.
    const directory = (!replace || name.endsWith('/')) && (await fs.lstat(source)).isDirectory();
    if (name.endsWith('/') && !directory)
      throw Object.assign(Error('Not a directory.'), {code: 'ENOTDIR'});
    if (replace) {
      await fs.rename(source, target);
      this.refresh();
    } else if (directory) {
      // Directories cannot be hard-linked. Reserve the destination
      // exclusively before replacing the empty directory on POSIX.
      // Windows already refuses to rename over another directory.
      if (process.platform === 'win32') {
        if (lstatSync(target, {throwIfNoEntry: false}))
          throw Object.assign(Error('File already exists.'), {code: 'EEXIST'});
        await fs.rename(source, target);
      } else {
        await fs.mkdir(target, {mode: 0o700});
        const reserved = await fs.lstat(target, {bigint: true});
        try {await fs.rename(source, target);}
        catch (error) {
          // Keep the rename error if another writer moved or filled
          // the reservation. Only clean up our original directory.
          try {
            const current = await fs.lstat(target, {bigint: true});
            if (reserved.dev === current.dev && reserved.ino === current.ino)
              await fs.rmdir(target);
          } catch { /* The destination may already be gone. */ }
          throw error;
        }
      }
      this.refresh();
    } else {
      // Node has no RENAME_NOREPLACE. Publish the new name exclusively
      // before removing the old one, including for symbolic links.
      await fs.link(source, target);
      try {await fs.unlink(source);}
      finally {this.refresh();}
    }
  }

  async checkLinkTarget(target, file) {
    // Targets may not exist yet. Check their closest existing ancestor
    // without changing the relative spelling stored in the link.
    // Keep '..' after a symlink intact for realpath: it refers to the
    // parent of the link target, which need not contain the link itself.
    let current = path.isAbsolute(target) ? target : path.dirname(file) + path.sep + target;
    this.checkEntry(this.checked(current), '/');
    while (current !== this.root) {
      try {
        this.checkEntry(await this.canonical(current), '/');
        return;
      } catch (error) {
        if (error.code !== 'ENOENT') throw error;
        const parent = path.dirname(current);
        if (parent === current) throw error;
        current = parent;
      }
    }
  }

  async linkFile(name, destination, symbolic, replace) {
    const file = await this.writablePath(destination, false);
    let create;
    if (symbolic) {
      const base = this.root.endsWith(path.sep) ? this.root.slice(0, -1) : this.root;
      const target = name.startsWith('/') ? base + name : name;
      await this.checkLinkTarget(target, file);
      create = path => fs.symlink(target, path);
    } else {
      const source = await this.writablePath(name, false);
      const info = await fs.lstat(source);
      if (info.isSymbolicLink()) await this.checkLinkTarget(await fs.readlink(source), file);
      else if (!info.isFile()) throw Error('Not a regular file.');
      create = path => fs.link(source, path);
    }
    if (!replace) await create(file);
    else {
      // Prepare the link first so a failed replacement preserves the old
      // entry. rename is a no-op if both names refer to the same inode.
      const temporary = path.join(path.dirname(file), '.mirimacs-' + crypto.randomUUID());
      await create(temporary);
      try {await fs.rename(temporary, file);}
      finally {
        try {await fs.unlink(temporary);}
        catch (error) {if (error.code !== 'ENOENT') throw error;}
      }
    }
    this.refresh();
  }

  async copyFile(name, destination, replace, keepTime, ownership, permissions, modes) {
    // Follow an existing target only after checking its canonical path.
    // Never truncate first: source and destination may share an inode.
    const {O_RDONLY, O_WRONLY, O_CREAT, O_EXCL, O_NOFOLLOW = 0, O_NOCTTY = 0, O_NONBLOCK = 0} = fs.constants;
    const flags = O_NOFOLLOW | O_NOCTTY | O_NONBLOCK;
    const input = await this.writablePath(name, true);
    if (!(await fs.stat(input)).isFile()) throw Error('Not a regular file.');
    const source = await fs.open(input, O_RDONLY | flags);
    try {
      const info = await source.stat({bigint: true});
      if (!info.isFile()) throw Error('Not a regular file.');
      const mode = Number(info.mode) & 0o777;
      const target = await this.writablePath(destination, false);
      let out, sink;
      try {
        out = await fs.open(target, O_WRONLY | O_CREAT | O_EXCL | flags, mode & modes);
      } catch (error) {
        if (error.code !== 'EEXIST' || !replace) throw error;
        const file = await this.writablePath(destination, true);
        const existing = await fs.stat(file, {bigint: true});
        if (!existing.isFile()) {
          // process-file can copy stderr to the null device. Allow only
          // the byte stream, never truncation or device metadata changes.
          if (keepTime || ownership || permissions || !(await isNullDevice(existing)))
            throw Error('Not a regular file.');
          sink = existing;
        }
        out = await fs.open(file, O_WRONLY | flags);
      }
      try {
        const to = await out.stat({bigint: true});
        if (sink) {
          if (!sameDevice(sink, to)) throw Error('Device changed before writing.');
        } else {
          if (!to.isFile()) throw Error('Not a regular file.');
          if (info.ino === to.ino && info.dev === to.dev)
            throw Error('Input and output files are the same.');
          await out.truncate(0);
        }
        await out.writeFile(source.createReadStream({autoClose: false}));
        if (ownership && process.platform !== 'win32') {
          try {await out.chown(Number(info.uid), Number(info.gid));}
          catch (error) {if (error.code !== 'EPERM') throw error;}
        }
        if (permissions) await out.chmod(mode);
        if (keepTime) {
          try {await out.utimes(fileTime(Number(info.atimeNs) / 1e9), fileTime(Number(info.mtimeNs) / 1e9));}
          catch (error) {throw Object.assign(Error(error.message), {code: 'FILEDATE'});}
        }
      } finally {
        this.refresh();
        await out.close();
      }
    } finally {await source.close();}
  }

  save = async (name, contents, previous, modes, sync, operation) => {
    const append = operation === 1, overwrite = operation === 2;
    const checked = typeof previous === 'string' || previous instanceof Uint8Array;
    const replace = checked || overwrite;
    if (checked) previous = Buffer.from(previous);
    const file = await this.writablePath(name, replace);
    if (replace && (append || overwrite)) {
      // Appending or writing where we cannot create a temporary file
      // requires updating the existing file. Check before truncating.
      const bytes = Buffer.from(contents);
      if (append && !bytes.subarray(0, previous.length).equals(previous)) throw Error('Invalid append.');
      if (!(await fs.stat(file)).isFile()) throw Error('Not a regular file.');
      const {O_WRONLY, O_RDWR, O_APPEND, O_NOFOLLOW = 0} = fs.constants;
      const out = await fs.open(file, (checked ? O_RDWR : O_WRONLY) | (append ? O_APPEND : 0) | O_NOFOLLOW);
      try {
        if (!(await out.stat()).isFile()) throw Error('Not a regular file.');
        if (checked && !(await out.readFile()).equals(previous))
          throw Error('File changed on disk. Save to a different file.');
        if (append) await out.appendFile(bytes.subarray(previous.length));
        else {
          // A comparison above may have advanced the descriptor offset.
          await out.truncate(0);
          for (let offset = 0; offset < bytes.length;) {
            const {bytesWritten} = await out.write(bytes, offset, bytes.length - offset, offset);
            if (!bytesWritten) throw Error('Incomplete file write.');
            offset += bytesWritten;
          }
        }
        if (sync) await out.sync();
      } finally {
        this.refresh();
        await out.close();
      }
      return;
    }
    let temporary = path.join(path.dirname(file), '.mirimacs-' + crypto.randomUUID());
    const out = await fs.open(temporary, 'wx', replace ? 0o600 : modes & 0o666);
    try {
      try {
        await out.writeFile(contents);
        if (replace) {
          const info = await fs.stat(file);
          if (!info.isFile()) throw Error('Not a regular file.');
          await fs.access(file, fs.constants.W_OK);
          await out.chmod(info.mode & 0o777);
        }
        if (sync) await out.sync();
      } finally {
        await out.close();
      }
      if (replace) {
        // mtime alone can miss multiple writes in the same second.
        if (!(await fs.readFile(file)).equals(previous))
          throw Error('File changed on disk. Save to a different file.');
        await fs.rename(temporary, file);
        temporary = undefined;
      } else {
        // Publish the completed file only if the destination is still free.
        try {await fs.link(temporary, file);}
        catch (error) {
          // Keep the error code so make-temp-file can retry on a collision.
          if (error.code === 'EEXIST') error.message = 'File already exists. Choose a different name.';
          throw error;
        }
      }
      this.refresh();
    } finally {
      if (temporary) await fs.unlink(temporary);
    }
  };
}

export function mountEditorFiles(vm, directory) {
  const root = realpathSync(directory ?? path.parse(process.cwd()).root);
  if (!statSync(root).isDirectory()) throw Error('Expected a directory.');
  return new EditorFilesystem(vm, root);
}
