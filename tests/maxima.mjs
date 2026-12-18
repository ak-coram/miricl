// The shipped manual examples execute against the optimized dynamic image.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import {createMaxima} from '../scripts/maxima.mjs';
import {examples} from '../maxima/examples.mjs';
const image = process.argv[2] ?? 'miricl.wasm';
const core = process.argv[3] ?? 'build/maxima/maxima-optimized.wasm';
let prompt = text => assert.fail(`Unexpected Maxima prompt: ${text}`);
const session = await createMaxima(fs.readFileSync(image), fs.readFileSync(core), {
  onPrompt: text => prompt(text),
});
try {
  assert.equal(session.vm.evaluate(`(and (compiled-function-p #'maxima::meval)
    (plusp (miricl-compiler::compiler-primitive 26 #'maxima::meval))
    (eq miricl-compiler::*compiler-state* :ready)
    (eq miricl-compiler::*compiler-origin* :image)
    (boundp 'cl-user::*maxima-build-time*))`).output, 'T\n');
  assert.doesNotMatch(session.startup, /unable to set up the help system/);
  for (const example of examples) {
    const result = await session.evaluate(example.code);
    assert.ok(result.results.at(-1)?.text.includes(example.expected), `${example.id}: ${JSON.stringify(result)}`);
    if (example.expected === '0') assert.equal(result.results.at(-1).text, '0');
    assert.doesNotMatch(result.output, /Maxima encountered a Lisp error|incorrect syntax/);
    console.log(`PASS Maxima manual example: ${example.title}`);
  }
  const result = await session.evaluate('f(x):=x^2$ f(7);');
  assert.equal(result.results.at(-1).text, '49');
  assert.equal((await session.evaluate('%+1;')).results.at(-1).text, '50');
  assert.equal(session.vm.evaluate('(probe-file "/maxima/share/lapack/lapack.mac")').output, 'NIL\n');
  assert.equal(session.vm.evaluate('miricl-compiler::*compiler-origin*').output, ':IMAGE\n');
  if (session.vm.threads) {
    let prompts = 0;
    prompt = () => {
      if (++prompts === 1) session.answer('40');
      else setImmediate(() => session.answer('2;'));
    };
    const sum = await session.evaluate('read("First") + read("Second");');
    assert.equal(sum.results.at(-1)?.text, '42');
    assert.equal(prompts, 2);

    const asked = Promise.withResolvers();
    prompt = asked.resolve;
    const pending = session.evaluate('read("Cancelled");');
    await Promise.race([asked.promise, pending.then(() => assert.fail('Missing Maxima prompt'))]);
    await assert.rejects(session.evaluate('1;'), /already evaluating/u);
    session.close();
    await assert.rejects(pending, /closed/iu);
    session.answer('late reply');
  }
  console.log('Maxima core: manual examples, definitions and session state pass without a source filesystem.');
} finally {session.close();}
