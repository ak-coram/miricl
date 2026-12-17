// The worksheets mount the same ordinary, self-contained ES module. Keep
// its npm license in the file, including for the single-page distribution.
// CLI equivalent before adding the license banner:
// node_modules/.bin/rolldown node_modules/chess.js/dist/esm/chess.js --format esm --minify --file chess.mjs
import {readFile} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {rolldown} from 'rolldown';

export async function chessModule() {
  const pkg = new URL('../node_modules/chess.js/', import.meta.url);
  const {module} = JSON.parse(await readFile(new URL('package.json', pkg)));
  const license = await readFile(new URL('LICENSE', pkg), 'utf8');
  const build = await rolldown({input: fileURLToPath(new URL(module, pkg)), platform: 'browser'});
  try {
    const {output} = await build.generate({format: 'esm', minify: true,
      banner: '/*! chess.js\n' + license + '\n*/'});
    const [chunk] = output;
    if (output.length !== 1 || chunk.type !== 'chunk' || chunk.imports.length || chunk.dynamicImports.length)
      throw new Error('Expected one self-contained chess.js ES module.');
    return Buffer.from(chunk.code);
  } finally { await build.close(); }
}

if (import.meta.main) process.stdout.write((await chessModule()).toString('base64'));
