// Ordinary reads use the mounted CL filesystem. Editor saves need an
// exclusive create or a checked replacement, neither provided by OPEN.
import fs from 'node:fs/promises';
import {accessSync, existsSync, lstatSync, opendirSync, readlinkSync, realpathSync, statSync} from 'node:fs';
import path from 'node:path';
import {HostFilesystem} from '../scripts/host-filesystem.mjs';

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
      throw Error('File is outside the selected directory.');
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
  attributes(name) {
    try {return lstatSync(this.entry(name), {bigint: true});}
    catch {return null;}
  }
  symlink(name) {
    try {return readlinkSync(this.entry(name)).split(path.sep).join('/');}
    catch {return null;}
  }

  async stat(name) {
    // HostFilesystem.operation also calls stat before reading bytes.
    if (this.root !== path.parse(this.root).root) {
      try {await this.canonical(this.resolve(name));}
      catch (error) {
        if (error.code === 'ENOENT' || error.code === 'ENOTDIR') return null;
        throw error;
      }
    }
    return super.stat(name);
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
    const top = path.relative(this.root, file).split(path.sep, 1)[0];
    if (top === '.mirimacs' || (top.toLowerCase() === '.mirimacs' && this.caseInsensitive(name)))
      throw Error('Reserved editor library.');
    return file;
  }

  async makeDirectory(name, modes) {
    await fs.mkdir(await this.writablePath(name, false), {mode: modes & 0o777});
    this.refresh();
  }

  save = async (name, text, previous, modes) => {
    const replace = typeof previous === 'string';
    const file = await this.writablePath(name, replace);
    let temporary = path.join(path.dirname(file), '.mirimacs-' + crypto.randomUUID());
    const out = await fs.open(temporary, 'wx', replace ? 0o600 : modes & 0o666);
    try {
      try {
        await out.writeFile(text, 'utf8');
        if (replace) {
          const info = await fs.stat(file);
          if (!info.isFile()) throw Error('Not a regular file.');
          await fs.access(file, fs.constants.W_OK);
          await out.chmod(info.mode & 0o777);
        }
      } finally {
        await out.close();
      }
      if (replace) {
        // mtime alone can miss multiple writes in the same second.
        if (!(await fs.readFile(file)).equals(Buffer.from(previous, 'utf8')))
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
