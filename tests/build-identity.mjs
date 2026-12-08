import assert from 'node:assert/strict';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

// Pass the commit of a clean build, or NIL for a dirty build.
const [revision, ...images] = process.argv.slice(2);
assert.ok(revision && images.length, 'Expected a revision or NIL and at least one runtime image');
const expected = revision === 'NIL' ? 'NIL' : JSON.stringify(revision);
for (const image of images) {
  const vm = await loadMiricl(image);
  try {
    const result = vm.evaluate('(list (lisp-implementation-type) (lisp-implementation-version))');
    assert.equal(result.output.trim(), `("miricl" ${expected})`, image);
  } finally {
    vm.close();
  }
}
