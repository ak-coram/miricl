// The pinned esh-module-autoload cookies mark complete top-level progns.
// Package those forms verbatim, including multiline docstrings. The regular
// autoloads in ldefs-boot.el do not include the Eshell module catalog.
import {readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';

// Discover the package-local catalogs while copying the pinned sources.
// Only inspect ASCII directives here. GNU loaddefs-gen reads the Lisp.
export function collectAutoloads(inputs, outputs, name, bytes) {
  const redirect = /^(?:;;;###([a-z0-9-]+)-autoload|;; generated-autoload-file: "((?:\.\.\/)?(?:[a-z0-9-]+-)?loaddefs\.el)")/gmu;
  for (const [, cookie, local] of bytes.toString('latin1').matchAll(redirect)) {
    // The editor needs the Eshell declarations before loaddefs-gen can run.
    if (cookie === 'esh-module') continue;
    const output = path.posix.join(path.posix.dirname(name), local ?? cookie + '-loaddefs.el');
    if (output.startsWith('../')) throw Error('Invalid autoload path in ' + name);
    inputs.add(name);
    outputs.add(output);
  }
}

export async function packageEshellModules(site, catalog) {
  const name = 'eshell/esh-module-loaddefs.el';
  const forms = [];
  for (const file of catalog) {
    if (!file.startsWith('eshell/em-')) continue;
    const source = await readFile(path.join(site, 'lisp', file), 'utf8');
    const parts = source.split(/^;;;###esh-module-autoload\n/mu);
    if (parts.length === 1) continue;
    const match = /^\(progn\n *\(defgroup eshell-[a-z-]+ nil\n[\s\S]*?\n +:group 'eshell-module\)\)\n/u.exec(parts[1]);
    if (parts.length !== 2 || !match) throw Error('Unexpected Eshell module cookie in ' + file);
    forms.push(';; ' + file + '\n' + match[0]);
  }
  if (!forms.length || catalog.includes(name)) throw Error('Unexpected Eshell catalog');
  await writeFile(path.join(site, 'lisp', name),
    ';;; Generated from esh-module-autoload cookies.  -*- lexical-binding: t; -*-\n' + forms.join('\n'));
  return name;
}
