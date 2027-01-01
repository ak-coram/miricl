// Development and build clients can mount a read-only tree. The local terminal
// additionally installs the mutation service in the runtime's third slot.
import fs from 'node:fs/promises';
import {writeFileSync} from 'node:fs';
import path from 'node:path';
import {DevFilesystem} from './dev-filesystem.mjs';
import {gzipImage} from './image-gzip.mjs';

// Bundles can have a different guest name. Retention reports share the
// publication channel, so check both the destination and the Wasm header.
function outputBytes(filename, bytes) {
  return /\.wasm\.gz$/iu.test(filename) && [0,97,115,109,1,0,0,0].every((b, i) => bytes[i] === b)
    ? gzipImage(bytes) : bytes;
}

export class HostFilesystem extends DevFilesystem {
  constructor(interpreter, directory = '.', writable = false) {
    // This service reads local files. A desktop host can have a non-HTTP
    // document location, which is unrelated to the filesystem mount.
    super(interpreter, null);
    this.root = path.resolve(directory);
    if (writable) {
      this.vm['filesystem-services'].set(2, this.serviceFunction);
      // SAVE-IMAGE runs synchronously inside the snapshot import.
      interpreter.writeImage = (name, bytes) => {
        const filename = this.resolve(name);
        writeFileSync(filename, outputBytes(filename, bytes));
        this.refresh();
      };
    }
  }
  detach() {
    const table = this.vm['filesystem-services'];
    if (table.length > 2 && table.get(2) === this.serviceFunction) {
      table.set(2, null);
      delete this.interpreter.writeImage;
    }
    super.detach();
  }
  resolve(name) {
    const filename = path.resolve(this.root, name.replace(/^\//, ''));
    if (filename !== this.root && !filename.startsWith(this.root.endsWith(path.sep) ? this.root : this.root + path.sep))
      throw new Error('File is outside the selected directory.');
    return filename;
  }
  async stat(name) {
    try {
      const info = await fs.stat(this.resolve(name));
      return info.isDirectory() || info.isFile()
        ? {kind: info.isDirectory() ? 2 : 5, date: Math.floor(info.mtimeMs / 1000) + 2208988800} : null;
    } catch (error) { if (['ENOENT', 'ENOTDIR'].includes(error.code)) return null; throw error; }
  }
  async list(name) {
    try {
      const entries = await fs.readdir(this.resolve(name), {withFileTypes: true});
      const result = [];
      for (const entry of entries) {
        const info = entry.isSymbolicLink() ? await this.stat(`${name}/${entry.name}`) :
          {kind: entry.isDirectory() ? 2 : entry.isFile() ? 5 : 0};
        if (info?.kind === 2 || info?.kind === 5) result.push([entry.name, info.kind === 2]);
      }
      return result;
    } catch (error) { if (['ENOENT', 'ENOTDIR'].includes(error.code)) return null; throw error; }
  }
  async operation(op, name, signal, cache) {
    if (op >= 5) {
      if (op === 9) await fs.rename(this.resolve(name[0]), this.resolve(name[1]));
      else {
        const file = this.resolve(name);
        if (op === 5) {
          const [start, length] = this.vm['filesystem-data'](this.js.makeText(name));
          const bytes = new Uint8Array(this.vm.memory.buffer, start, length).slice();
          await fs.writeFile(file, bytes, {signal});
        } else if (op === 6) await fs.unlink(file);
        else if (op === 7) await fs.mkdir(file);
        else if (op === 8) await fs.rmdir(file);
        else throw new Error('Unknown file operation.');
      }
      this.refresh();
      return true;
    }
    if (op === 3) throw new Error('Publishing is handled at the synchronous service boundary.');
    if (op !== 1) return super.operation(op, name, signal, cache);
    const stat = await this.stat(name);
    return stat?.kind === 5 ? {bytes: await fs.readFile(this.resolve(name)), date: stat.date} : null;
  }
  convert(op, path, result) {
    return op >= 5 ? this.js.bool(result) : super.convert(op, path, result);
  }
  // Publishing cannot reenter the evaluator to read a file while Lisp is active.
  service(op, name, value) {
    if (op !== 3) return super.service(op, name, value);
    const filename = this.js.text(name);
    this.published ??= new Set();
    this.published.add(filename);
    return [this.js.bool(true), 0];
  }
  async publishFile(name, target = name) {
    const filename = this.resolve(target);
    const bytes = await this.interpreter.readFile(name);
    await fs.mkdir(path.dirname(filename), {recursive: true});
    await fs.writeFile(filename, outputBytes(filename, bytes));
  }
  async publish() {
    for (const name of this.published ?? []) await this.publishFile(name);
    this.published?.clear();
  }
}
