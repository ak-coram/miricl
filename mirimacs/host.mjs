// Each display owns a VM. Transfer keys and strings as values, never source.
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

async function readAsset(directory, name) {
  const root = new URL(directory, import.meta.url);
  const url = new URL(name.split('/').map(encodeURIComponent).join('/'), root);
  if (!url.href.startsWith(root.href)) throw Error('Invalid asset name.');
  let bytes;
  if (root.protocol === 'file:' && globalThis.process?.versions?.node) {
    const {readFile} = await import('node:fs/promises');
    bytes = await readFile(url);
  } else {
    const response = await fetch(url, {redirect: 'error'});
    if (!response.ok) throw Error('Failed to load ' + name + ' (' + response.status + ')');
    bytes = await response.arrayBuffer();
  }
  return decodeSource(bytes instanceof Uint8Array ? bytes : new Uint8Array(bytes), name);
}

async function source(name) {
  if (!name.endsWith('.el')) throw Error('Invalid library name.');
  return readAsset('./lisp/', name);
}

async function charset(name) {
  if (!/^[a-z0-9_-]+$/iu.test(name)) throw Error('Invalid charset name.');
  return readAsset('./charsets/', name + '.map');
}

// A build uses the same catalog and decoding as the editor, without
// granting access to a user's directory or a writable file service.
function noFileService() {throw Error('No file service while building.');}

// Query the host time zone database at the requested instant.  Use a
// fixed locale for the machine-readable GMT offset, including DST.
function timeZone(ms, zone) {
  // POSIX fixed zones use the opposite sign from Emacs's seconds east.
  const fixed = /^([A-Za-z]{3,})([+-]?)(\d{1,2})(?::([0-5]\d)(?::([0-5]\d))?)?$/u.exec(zone);
  if (fixed) {
    const [, name, sign, hours, minutes = 0, seconds = 0] = fixed;
    return {offset: (sign === '-' ? 1 : -1) * (3600 * hours + 60 * minutes + Number(seconds)) || 0,
      name, daylight: false};
  }
  const part = timeZoneName => new Intl.DateTimeFormat('en-GB', {
    timeZone: zone ?? undefined, timeZoneName,
  }).formatToParts(ms).find(item => item.type === 'timeZoneName')?.value;
  const offset = part('longOffset');
  const match = /^GMT(?:([+-])(\d+):(\d\d)(?::(\d\d))?)?$/u.exec(offset);
  if (!match) throw Error('Unsupported host time zone offset');
  const [, sign, hours = 0, minutes = 0, seconds = 0] = match;
  // Intl has no dedicated DST flag. Only use an explicit indication,
  // otherwise leave it unknown as specified by decode-time.
  const label = part('long');
  return {offset: (sign === '-' ? -1 : 1) * (3600 * hours + 60 * minutes + Number(seconds)),
    name: part('short'), daylight: / (?:Daylight|Summer) Time$/u.test(label) ? true :
      / Standard Time$|^(?:Greenwich Mean Time|Coordinated Universal Time)$/u.test(label) ? false : -1};
}

export function editorImports({
  save = noFileService,
  makeDirectory = noFileService,
  defaultFileModes = () => 0o755,
  caseInsensitive = () => false,
  access = name => name === '/',
  regular = () => false,
  accessibleDirectory = name => name === '/',
} = {}) {
  return {mirimacs: {source, charset, timeZone, cells: (text, width) => cells(text, Infinity, width),
    save, makeDirectory, defaultFileModes, caseInsensitive, access, regular, accessibleDirectory}};
}

export async function openEditor({target, image, directory, file = '', columns = 80, rows = 22}) {
  let files, cwd = '/', home = '/';
  const vm = await loadMiricl(image, {
    processDirectory: target === 'node' ? name => files.processDirectory(name) : false,
    imports: editorImports({
      save: (...args) => files.save(...args),
      makeDirectory: (name, modes) => files.makeDirectory(name, modes),
      defaultFileModes: () => files.defaultFileModes(),
      caseInsensitive: name => files.caseInsensitive(name),
      access: (name, mode) => files.access(name, mode),
      regular: name => files.regular(name),
      accessibleDirectory: name => files.accessibleDirectory(name),
    }),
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
    const send = vm.elispFunction('mirimacs--connect')(target);
    let lines = [], faces, top = 0;
    async function dispatch(kind, value = '', width = columns, height = rows, name = '') {
      if (!Number.isSafeInteger(width) || !Number.isSafeInteger(height) || width <= 0 || height <= 0)
        throw RangeError('Expected positive integer viewport dimensions.');
      if (![kind, value, name].every(x => typeof x === 'string'))
        throw TypeError('Expected an editor event and text values.');
      const {lines: patch, faces: runs, offset, count, ...frame} = await send(kind, value, width, height, name, home);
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
        if (faces || runs) {
          faces = merge(faces, runs);
          if (!faces?.some(row => row?.length)) faces = undefined;
        }
      }
      top = frame.top;
      frame.lines = lines;
      if (faces) frame.faces = faces;
      return frame;
    }
    const frame = await dispatch('start', cwd, columns, rows, file);
    return {frame, dispatch, vm, close: () => vm.close()};
  } catch (error) {
    vm.close();
    throw error;
  }
}
