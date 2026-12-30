// Run the pinned Emacs charset rules entirely in a private build tree.
// Make writes its stamp and sed filter into srcdir, even out of tree.
import {execFileSync} from 'node:child_process';
import {cp, mkdir, mkdtemp, readFile, readdir, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';

export async function packageCharsets(upstream, sources, data) {
  const temp = await mkdtemp(path.join(tmpdir(), 'mirimacs-charsets-'));
  const awk = process.env.AWK || 'awk', env = {...process.env, LC_ALL: 'C'};
  const generated = [];
  try {
    await cp(path.join(upstream, 'admin/charsets'), path.join(temp, 'src'), {recursive: true});
    await mkdir(path.join(temp, 'etc/charsets'), {recursive: true});
    await mkdir(path.join(temp, 'lisp/international'), {recursive: true});
    execFileSync('make', ['-s', '-f', 'src/Makefile.in', 'SHELL=/bin/sh', 'AWK=' + awk,
      'srcdir=src', 'top_srcdir=.', 'top_builddir=.', 'all'], {cwd: temp, env});
    for (const name of (await readdir(path.join(temp, 'etc/charsets'))).sort()) {
      const file = 'charsets/' + name;
      const bytes = await readFile(path.join(temp, 'etc', file));
      if (!name.endsWith('.map') || !/^0x[0-9a-f]/imu.test(bytes.toString()))
        throw Error('Invalid generated charset map ' + name);
      data.set(file, bytes);
    }
    for (const name of ['cp51932.el', 'eucjp-ms.el']) {
      const file = 'international/' + name;
      sources.set(file, await readFile(path.join(temp, 'lisp', file)));
      generated.push(file);
    }
  } finally {await rm(temp, {recursive: true, force: true});}

  for (const [name, script, ...files] of [
    ['charscript', 'blocks.awk', 'Blocks.txt', 'emoji-data.txt'],
    ['emoji-zwj', 'emoji-zwj.awk', 'emoji-zwj-sequences.txt', 'emoji-sequences.txt'],
  ]) {
    const bytes = execFileSync(awk, ['-f', script, ...files],
      {cwd: path.join(upstream, 'admin/unidata'), env, maxBuffer: Infinity});
    sources.set('international/' + name + '.el', bytes);
    generated.push('international/' + name + '.el');
  }
  // Keep the large name table in the library archive. Loadup registers
  // its two properties and Mule fetches the table on first use.
  const local = file => readFile(new URL('../mirimacs/' + file, import.meta.url), 'utf8');
  const unicode = file => readFile(path.join(upstream, 'admin/unidata', file), 'utf8');
  const generator = await unicode('unidata-gen.el');
  const start = generator.indexOf('(defsubst unidata-decode-word ');
  const end = generator.indexOf('(defun unidata-get-decomposition ');
  if (start < 0 || end <= start) throw Error('Missing GNU Unicode name functions');
  const names = (await unicode('UnicodeData.txt')).trimEnd().split(/\r?\n/u).map(line => {
    const fields = line.split(';'), [code, name] = fields, old = fields[10];
    if (!/^[0-9A-F]+$/u.test(code) || !name || old === undefined) throw Error('Invalid UnicodeData record');
    return '(#x' + code + ' ' + JSON.stringify(name) + (old ? ' ' + JSON.stringify(old) : '') + ')';
  });
  const table = (await local('uni-name.el.in'))
    .replace('@name-functions@', () => generator.slice(start, end))
    .replace('@names@', () => names.join('\n'));
  sources.set('international/charprop.el', Buffer.from(await local('charprop.el')));
  sources.set('international/uni-name.el', Buffer.from(table));
  generated.push('international/charprop.el', 'international/uni-name.el');
  return generated;
}
