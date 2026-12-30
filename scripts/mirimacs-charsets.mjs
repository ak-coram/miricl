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
    // Let GNU's install rule produce the reference card version file.
    // This private tree has no configured manuals or top-level Makefile.
    for (const file of ['etc/refcards/emacsver.tex.in', 'build-aux/move-if-change'])
      await cp(path.join(upstream, file), path.join(temp, file));
    execFileSync('make', ['-s', '-f', path.join(upstream, 'Makefile.in'), 'SHELL=/bin/sh',
      'srcdir=.', 'version=31.1', 'texi_misc=', 'MAKEFILE_NAME=do-not-make-Makefile', 'etc-emacsver'],
      {cwd: temp, env});
    data.set('refcards/emacsver.tex', await readFile(path.join(temp, 'etc/refcards/emacsver.tex')));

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
  return generated;
}
