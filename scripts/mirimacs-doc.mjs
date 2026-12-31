import {readFile} from 'node:fs/promises';
import path from 'node:path';

// Same section order as src/Makefile.in's DOC rule. Use the fixed
// objects, leaving out configure-time extras like inotify and modules.
export async function packageDoc(upstream, files) {
  const read = name => readFile(path.join(upstream, 'src', name), 'utf8');
  const makefile = (await read('Makefile.in')).replace(/\\\n/gu, ' ');
  const objects = new Set();
  for (const variable of ['SOME_MACHINE_OBJECTS', 'base_obj']) {
    const line = makefile.split('\n').find(line => line.startsWith(variable + ' = '));
    if (!line) throw Error('Missing ' + variable + ' in src/Makefile.in');
    for (const name of line.split(/\s+/u))
      if (name.endsWith('.o') || name.endsWith('.c')) objects.add(name);
  }
  let doc = '';
  const globals = [];
  for (const object of objects) {
    const name = ['c', 'm'].map(ext => object.slice(0, -1) + ext)
      .find(file => files.has('src/' + file));
    if (!name) throw Error('Missing source file for ' + object);
    const text = await read(name);
    doc += '\x1fS' + object + '\n';
    const forms = [...text.matchAll(/^(DEFUN| +DEFVAR_[A-Z_]+) *\("([^"]+)",/gmu)];
    for (const [i, form] of forms.entries()) {
      const [, type, key] = form;
      const isFunction = type === 'DEFUN';
      // Reuse the pinned declarations before discarding their storage
      // classes in the DOC format. The target decides which names exist.
      const global = /^ +DEFVAR_(BOOL|INT|LISP)$/u.exec(type);
      if (global) globals.push(global[1], key);
      const tail = text.slice(form.index + form[0].length, forms[i + 1]?.index);
      // lib-src/make-docfile.c accepts the exact keyword doc: or a
      // quoted variable description. "doc :" isn't a doc keyword.
      const comment = /doc:\s*\/\*([\s\S]*?)\*\//u.exec(tail) ??
        (!isFunction && /^\s*\w+,\s*"((?:[^"\\]|\\.)*)"\s*\)/su.exec(tail));
      if (!comment) {
        if (/doc :\s*\/\*/u.test(tail)) continue;
        throw Error('Missing documentation in ' + name + ' for ' + key);
      }
      let entry = comment[1].trim().replace(/\\([\s\S])/gu, (_, c) =>
        c === 'n' ? '\n' : c === 't' ? '\t' : c === '\n' ? '' : c).replace(/ +\n/gu, '\n');
      if (/\nusage:/u.test(entry)) {
        entry = entry.replace(/\s*\nusage:\s*\([^ )]+/u, '\n\n(fn');
      } else if (isFunction) {
        const [, , min, max] = tail.split(',', 4).map(s => s.trim());
        const signature = /\)[^(]*\(([^()]*)\)/u.exec(tail.slice(comment.index + comment[0].length));
        const params = signature?.[1].split(',').map(p => /\w+$/u.exec(p.trim())?.[0])
          .filter(p => p !== 'void');
        if (!params || params.length !== +max || !Number.isInteger(+min) || params.some(p => !p))
          throw Error('Invalid parameter list in ' + name + ' for ' + key);
        const args = params.map((p, i) => (i === +min ? '&optional ' : '') +
          (p === 'defalt' ? 'DEFAULT' : p.toUpperCase().replaceAll('_', '-')));
        entry += '\n\n(fn' + (args.length ? ' ' + args.join(' ') : '') + ')';
      }
      doc += '\x1f' + (isFunction ? 'F' : 'V') + key + '\n' + entry;
    }
  }
  return {doc: Buffer.from(doc), globals};
}
