import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {adapterSource} from '../../scripts/build-adapter.mjs';

const external = await adapterSource();
const embedded = await adapterSource({terminal: false});
const sourceNote = /^[ \t]*\/\/~ .*/gm;
assert.ok(external.replace(sourceNote, '').startsWith(embedded),
  'The embedded core keeps executable text, directives and line breaks verbatim.');

// A line comment ignores the probe. In a block comment it ends the comment,
// in template text it opens an expression, and in a continued string one of
// the quotes ends the string. Each case then encounters an invalid token.
const probe = external.replace(sourceNote, '//~ */@ ${@} \'@ "@');
const parsed = spawnSync(process.execPath, ['--input-type=module', '--check'], {
  input: probe, encoding: 'utf8',
});
if (parsed.error) throw parsed.error;
assert.equal(parsed.status, 0, parsed.stderr);
