// Each editor owns a VM. Transfer keys and strings as values, never source.
import {loadMiricl} from './miricl-loader.mjs';
import {cells} from './display.mjs';

// UTF-8-Emacs extends UTF-8 with character codes that are not Unicode
// scalars. Keep the originals in a side table indexed by character, so
// neither the JS string nor the Lisp source coordinates lose alignment.
export function decodeSource(bytes, name) {
  const decoder = new TextDecoder('utf-8', {fatal: true});
  try {return decoder.decode(bytes);}
  catch {
    const invalid = () => {throw Error('Unsupported or invalid source encoding in ' + name);};
    const eol = bytes.indexOf(10);
    const header = new TextDecoder().decode(bytes.subarray(0, eol < 0 ? bytes.length : eol));
    if (!name.endsWith('.el') || !/-\*-[^\n]*\bcoding:\s*utf-8-emacs\s*(?:;|-\*-)/iu.test(header)) invalid();
    const parts = [], codes = [];
    let start = 0, position = 0;
    const append = end => {
      let text;
      try {text = new TextDecoder('utf-8', {fatal: true, ignoreBOM: start !== 0})
        .decode(bytes.subarray(start, end));}
      catch {invalid();}
      parts.push(text);
      for (const _ of text) position++;
    };
    for (let i = 0; i < bytes.length; i++) {
      const lead = bytes[i];
      if (lead !== 0xc0 && lead !== 0xc1 && (lead < 0xf4 || (lead === 0xf4 && bytes[i + 1] < 0x90))) continue;
      if (lead > 0xf8) invalid();
      append(i);
      // src/character.h uses C0/C1 for raw bytes, F8 for 5-byte codes.
      const length = lead < 0xc2 ? 2 : lead === 0xf8 ? 5 : 4;
      let code = length === 2 ? lead & 1 : lead & 7;
      for (let j = 1; j < length; j++) {
        const tail = bytes[++i];
        if ((tail & 0xc0) !== 0x80) invalid();
        code = (code << 6) | (tail & 63);
      }
      if (length === 2) code += 0x3fff80;
      else if (code > 0x3fff7f || code < (length === 5 ? 0x200000 : 0x110000)) invalid();
      codes.push(position++, code);
      parts.push('\ufffd');
      start = i + 1;
    }
    append(bytes.length);
    return {text: parts.join(''), codes};
  }
}

// lisp.tar starts with an index of [relative name, byte length] pairs.
// Keep it lazy. Opening *scratch* needs neither the index nor any source.
export function libraryReader(url = new URL('./lisp.tar', import.meta.url)) {
  let index, whole, total;
  async function read(start, length) {
    const end = start + length;
    if (!Number.isSafeInteger(end) || (total !== undefined && end > total))
      throw Error('Invalid range in lisp.tar');
    if (whole) return whole.subarray(start, end);
    if (url.protocol === 'file:' && globalThis.process?.versions?.node) {
      const {open} = await import('node:fs/promises');
      const file = await open(url, 'r');
      try {
        total ??= (await file.stat()).size;
        if (end > total) throw Error('Truncated lisp.tar');
        const bytes = new Uint8Array(length);
        for (let offset = 0; offset < length;) {
          const {bytesRead} = await file.read(bytes, offset, length - offset, start + offset);
          if (!bytesRead) throw Error('Truncated lisp.tar');
          offset += bytesRead;
        }
        return bytes;
      } finally {await file.close();}
    }
    const span = start + '-' + (end - 1);
    const response = await fetch(url, {headers: {Range: 'bytes=' + span}, redirect: 'error'});
    if (response.status === 200) {
      // Static hosts may ignore Range. Reuse that response for later loads.
      const bytes = new Uint8Array(await response.arrayBuffer());
      if (end > bytes.length || (total !== undefined && bytes.length !== total))
        throw Error('Truncated or inconsistent lisp.tar');
      total = bytes.length;
      whole = bytes;
      return bytes.subarray(start, end);
    }
    if (response.status !== 206) throw Error('Failed to load lisp.tar (' + response.status + ')');
    // Cross-origin hosts may hide Content-Range. Always check the actual
    // length and the tar member name and size before decoding Lisp.
    const range = response.headers.get('Content-Range');
    if (range !== null) {
      const size = Number(range.split('/')[1]);
      if (!Number.isSafeInteger(size) || size < end || range !== 'bytes ' + span + '/' + size ||
          (total !== undefined && size !== total)) throw Error('Unexpected Content-Range for lisp.tar');
      total = size;
    }
    const bytes = new Uint8Array(await response.arrayBuffer());
    if (bytes.length !== length) throw Error('Truncated response for lisp.tar');
    return bytes;
  }
  const decoder = new TextDecoder('utf-8', {fatal: true});
  function memberSize(bytes, name) {
    const field = (start, width) => decoder.decode(bytes.subarray(start, start + width)).split('\0')[0];
    const size = field(124, 12);
    if (field(0, 100) !== name || field(257, 6) !== 'ustar' || bytes[156] !== 48 || !/^[0-7]+$/u.test(size))
      throw Error('Invalid lisp.tar member ' + name);
    return parseInt(size, 8);
  }
  async function catalog() {
    const size = memberSize(await read(0, 512), 'index.json');
    const entries = JSON.parse(decoder.decode(await read(512, size)));
    if (!Array.isArray(entries)) throw Error('Invalid lisp.tar index');
    const files = new Map();
    const padded = size => Math.ceil(size / 512) * 512;
    let offset = 512 + padded(size);
    for (const entry of entries) {
      if (!Array.isArray(entry) || entry.length !== 2) throw Error('Invalid lisp.tar index entry');
      const [name, length] = entry;
      if (typeof name !== 'string' || !name.endsWith('.el') || files.has(name) ||
          !Number.isSafeInteger(length) || length < 0) throw Error('Invalid lisp.tar entry ' + name);
      files.set(name, {offset, length});
      offset += 512 + padded(length);
    }
    if (!Number.isSafeInteger(offset) || (total !== undefined && offset + 1024 !== total))
      throw Error('Invalid lisp.tar size');
    return files;
  }
  return async name => {
    index ??= catalog().catch(error => {
      index = whole = total = undefined;
      throw error;
    });
    const file = (await index).get(name);
    if (!file) throw Error('No such library in lisp.tar: ' + name);
    const bytes = await read(file.offset, 512 + file.length);
    if (memberSize(bytes, 'lisp/' + name) !== file.length) throw Error('Wrong size for ' + name);
    return bytes.subarray(512);
  };
}

// A build uses the same catalog and decoding as the editor, without
// granting access to a user's directory or a writable file service.
function noFileService() {throw Error('No file service while building.');}

export function editorImports({
  source,
  redisplay = () => {},
  save = noFileService,
  makeDirectory = noFileService,
  listDirectory = noFileService,
  readDevice = noFileService,
  deleteFile = noFileService,
  renameFile = noFileService,
  copyFile = noFileService,
  linkFile = noFileService,
  readLock = noFileService,
  removeLock = noFileService,
  setFileModes = noFileService,
  setFileTimes = noFileService,
  defaultFileModes = () => 0o755,
  caseInsensitive = () => false,
  access = name => name === '/',
  regular = () => false,
  symlink = () => null,
  attributes = () => null,
  fileSystemInfo = () => null,
  accessibleDirectory = name => name === '/',
} = {}) {
  if (!source) {
    const read = libraryReader();
    source = async name => decodeSource(await read(name), name);
  }
  return {mirimacs: {source, redisplay, cells: (text, width) => cells(text, Infinity, width),
    save, makeDirectory, listDirectory, readDevice, deleteFile, renameFile, copyFile, linkFile, setFileModes, setFileTimes, defaultFileModes,
    readLock, removeLock, caseInsensitive, access, regular, symlink, attributes, fileSystemInfo, accessibleDirectory}};
}

export async function openEditor({target, image, directory, file = '', columns = 80, rows = 22, onOutput,
  jsBundle, moduleDirectory, canvas = false, clipboard, servers}) {
  let files, redisplay, cwd = '/', home = '/';
  const vm = await loadMiricl(image, {
    onOutput: servers?.output ?? onOutput, jsBundle, moduleDirectory,
    processDirectory: target === 'node' ? name => files.processDirectory(name) : false,
    imports: {...servers?.imports, ...editorImports({
      redisplay: patch => redisplay?.(patch),
      save: (...args) => files.save(...args),
      makeDirectory: (name, modes) => files.makeDirectory(name, modes),
      listDirectory: name => files.list(name),
      readDevice: (name, end) => files.readDevice(name, end),
      deleteFile: (name, directory) => files.deleteFile(name, directory),
      renameFile: (name, destination, replace) => files.renameFile(name, destination, replace),
      copyFile: (...args) => files.copyFile(...args),
      linkFile: (from, to, symbolic, replace) => files.linkFile(from, to, symbolic, replace),
      readLock: name => files.readLock(name),
      removeLock: (name, id, data) => files.removeLock(name, id, data),
      setFileModes: (name, mode, nofollow) => files.setFileModes(name, mode, nofollow),
      setFileTimes: (name, stamp, nofollow) => files.setFileTimes(name, stamp, nofollow),
      defaultFileModes: () => files.defaultFileModes(),
      caseInsensitive: name => files.caseInsensitive(name),
      access: (name, mode) => files.access(name, mode),
      regular: name => files.regular(name),
      symlink: name => files.symlink(name),
      attributes: (name, follow) => files.attributes(name, follow),
      fileSystemInfo: name => files.fileSystemInfo(name),
      accessibleDirectory: name => files.accessibleDirectory(name),
    })},
  });
  try {
    if (target === 'node') {
      const {mountEditorFiles} = await import('./node-files.mjs');
      files = mountEditorFiles(vm, directory);
      if (directory === undefined) {
        const path = await import('node:path');
        const {homedir} = await import('node:os');
        const guest = name => '/' + path.relative(files.root, name).split(path.sep).join('/');
        cwd = guest(process.cwd());
        home = guest(homedir());
      }
    } else if (target !== 'browser') throw Error('Expected node or browser.');
    const root = files && directory === undefined && process.platform === 'win32' ? files.root : false;
    const send = vm.elispFunction('mirimacs--connect')(target, root, directory !== undefined);
    if (canvas) vm.elispFunction('mirimacs--attach-canvas')(clipboard ?? false);
    let lines = [], faces, hover, overflow, top = 0;
    async function dispatch(kind, value = '', width = columns, height = rows, name = '') {
      if (!Number.isSafeInteger(width) || !Number.isSafeInteger(height) || width <= 0 || height <= 0)
        throw RangeError('Expected positive integer viewport dimensions.');
      if (![kind, value, name].every(x => typeof x === 'string'))
        throw TypeError('Expected an editor event and text values.');
      const result = await send(kind, value, width, height, name, home);
      return kind === 'help-echo' ? result : snapshot(result);
    }
    function snapshot({lines: patch, faces: runs, hover: targets, overflow: clipped, offset, count, ...frame}) {
      // Frames handed to a slow display must remain valid while the VM
      // processes further input. Motion alone reuses the whole snapshot.
      const shift = frame.top - top;
      if (shift || patch.length || count !== lines.length) {
        // A patch replaces text and properties together. Missing runs
        // clear the changed rows, even if the characters stayed the same.
        const merge = (previous, next) => {
          if (patch.length === count) return next;
          const start = Math.max(0, shift);
          const rows = previous?.slice(start, start + count) ?? [];
          rows.length = count;
          if (shift < 0) rows.copyWithin(-shift, 0);
          for (let i = 0; i < patch.length; ++i) rows[i + offset] = next?.[i];
          return rows;
        };
        lines = merge(lines, patch);
        if (overflow || clipped) {
          overflow = merge(overflow, clipped);
          if (!overflow?.some(Boolean)) overflow = undefined;
        }
        if (faces || runs) {
          faces = merge(faces, runs);
          if (!faces?.some(row => row?.length)) faces = undefined;
        }
        if (hover || targets) {
          hover = merge(hover, targets);
          if (!hover?.some(row => row?.length)) hover = undefined;
        }
      }
      top = frame.top;
      frame.lines = lines;
      if (overflow) frame.overflow = overflow;
      if (faces) frame.faces = faces;
      if (hover) frame.hover = hover;
      return frame;
    }
    // A synchronous callback can request a quit while the command's
    // async callback is suspended at a scheduler checkpoint.
    const interrupt = vm.elispFunction('mirimacs--interrupt');
    const editor = {dispatch, interrupt, vm, filesystem: files, close() {
      servers?.close();
      return vm.close();
    }};
    // Lisp can request a frame in the middle of a command. Consume
    // every patch even when the display hasn't attached yet.
    redisplay = patch => {
      const frame = snapshot(patch);
      editor.onRedisplay?.(frame);
    };
    editor.frame = await dispatch('start', cwd, columns, rows, file);
    return editor;
  } catch (error) {
    vm.close();
    throw error;
  }
}
