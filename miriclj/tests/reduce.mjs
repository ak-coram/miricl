import assert from 'node:assert/strict';
import fs from 'node:fs/promises';

const fixture = file => fs.readFile(new URL(file, import.meta.url), 'utf8');

export async function checkReduce(session, mode) {
  const file = 'reduce.clj';
  const checks = await session.evaluate(await fixture(file), {file, mode});
  assert.equal(checks.value, ':reduce-passed', checks.output);
  session.vm.mountFile('/test-core.clj', await fixture('../core.clj'));
  session.vm.mountFile('/reduce.lisp', await fixture('reduce.lisp'));
  const run = async source => (await session.vm.evaluateAsync(source, {eof: true})).output.trim();
  await run('(load "/reduce.lisp")');
  assert.equal(await run(`(miriclj::check-reduce-linking :${mode})`), ':REDUCE-LINKING-PASSED');
}
