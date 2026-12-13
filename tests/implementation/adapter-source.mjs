import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {adapterSource} from '../../scripts/build-adapter.mjs';

const external = await adapterSource();
const embedded = await adapterSource({terminal: false});
const sourceNote = /^[ \t]*\/\/~ .*/gm;
const indentation = /^[ \t]+/gm;
const core = external.split('\n', embedded.split('\n').length).join('\n').replace(sourceNote, '');
assert.equal(core.replace(indentation, ''), embedded,
  'Embedding removes only developer notes and indentation, retaining line breaks.');

function checkModule(input) {
  const parsed = spawnSync(process.execPath, ['--input-type=module', '--check'], {
    input, encoding: 'utf8',
  });
  if (parsed.error) throw parsed.error;
  assert.equal(parsed.status, 0, parsed.stderr);
}

// A line comment ignores the probe. In a block comment it ends the comment,
// in template text it opens an expression, and in a continued string one of
// the quotes ends the string. Each case then encounters an invalid token.
checkModule(external.replace(sourceNote, '//~ */@ ${@} \'@ "@'));

// Indentation must be whitespace between tokens. A block comment is valid
// there, but exposes an invalid expression in template text or a broken
// quote in a continued string.
checkModule(core.replace(indentation, '/* ${@} \'@ "@ */'));
