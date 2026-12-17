// node tests/go-model.mjs [gocl|goclj] [runtime directory]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {checkPosition, fork, navigation, rules} from './go-study.mjs';

const start = {id: 0, parent: null, depth: 0, size: 9, children: [], count: 1,
  move: 'Start', turn: 'B', black: 0, white: 0, review: false, board: '.'.repeat(81), error: null};

function through(act, steps) {
  let position = act('inspect', null);
  for (const {action, arg, expect} of steps) {
    const before = position;
    position = act(action, arg ?? null);
    checkPosition(position, {error: null, ...expect});
    assert.equal(position.board.length, position.size ** 2);
    assert.match(position.board, /^[.BW]+$/u);
    if (expect.error) assert.deepEqual(position, {...before, error: expect.error});
  }
  return position;
}

function variations(act) {
  // Selecting a descendant changes redo at *every* fork along its path.
  const step = (action, arg) => act(action, arg ?? null);
  checkPosition(step('next'), {id: 4});
  checkPosition(step('play', 'D4'), {id: 5, turn: 'B'});
  checkPosition(step('select', 3), {id: 3});
  checkPosition(step('previous'), {id: 3});
  checkPosition(step('play', 'E5'), {id: 6, turn: 'B'});
  for (const [parent, leaf] of [[4, 5], [3, 6]]) {
    const target = step('select', leaf);
    step('select', 0);
    checkPosition(step('undo'), {id: 0});
    for (const id of [1, 2, parent, leaf]) checkPosition(step('redo'), {id});
    assert.deepEqual(step('redo'), target);
  }
  const before = step('inspect');
  for (const coordinate of ['', 'A0', 'I1', 'K9', 'J10', 'A01', 'B1x', '9A', 'a1'])
    assert.deepEqual(step('play', coordinate), {...before, error: 'outside'});
  for (const id of [-1, 7]) assert.deepEqual(step('select', id), before);
  assert.deepEqual(step('size', 12), before);

  // Pass is always legal, even after review. Identical boards at different
  // depths remain distinct, and replaying the same pass reuses the child.
  assert.deepEqual(step('reset'), start);
  for (let id = 1; id <= 32; ++id)
    checkPosition(step('pass'), {id, depth: id, count: id + 1, parent: id - 1,
      turn: id % 2 ? 'W' : 'B', move: 'Pass', review: id >= 2, board: start.board});
  step('select', 15);
  checkPosition(step('pass'), {id: 16, count: 33, children: [17]});
  checkPosition(step('play', 'J9'), {id: 33, depth: 17, turn: 'W', review: false, stones: {J9: 'B'}});
  checkPosition(step('undo'), {id: 16, children: [17, 33], board: start.board, review: true});
}

async function connect(app, vm, mode, fresh, callback) {
  if (app === 'goclj') {
    if (fresh) {
      for (const file of ['goclj/model.clj', 'tests/goclj-model.clj']) {
        const result = await vm.evaluateClojure(await readFile(file, 'utf8'), {file, mode});
        assert.ok(!result.aborted, result.output);
      }
      assert.equal(vm.clojureFunction('goclj.test/check-persistence!')(), true);
    }
    return vm.clojureFunction('goclj.test/act!');
  }
  if (fresh) {
    vm.mountFile('/model.lisp', await readFile('gocl/model.lisp'));
    vm.mountFile('/gocl-model.lisp', await readFile('tests/gocl-model.lisp'));
    await vm.evaluateAsync(`(setq miricl-compiler:*compile-evaluations* ${mode === 'native' ? 't' : ':interpreted'})
      (load "/model.lisp") (load "/gocl-model.lisp")`, {eof: true});
  }
  await vm.evaluateAsync('(gocl-test:connect)', {eof: true});
  assert.equal(typeof callback.act, 'function');
  return callback.act;
}

async function test(app, mode, directory) {
  const image = app === 'goclj'
    ? 'build/miriclj/site/miriclj-image.wasm.gz'
    : path.join(directory, 'miricl.wasm');
  const callback = {register(fn) {callback.act = fn;}};
  const options = {imports: {goTest: callback}};
  let saved, branch;
  const vm = await loadMiricl(image, options);
  try {
    const act = await connect(app, vm, mode, true, callback);
    assert.deepEqual(act('inspect', null), start);
    branch = through(act, fork);
    saved = vm.saveImage();
    assert.deepEqual(through(act, navigation), branch);
  } finally {vm.close();}
  delete callback.act;
  const restored = await loadMiricl(saved, options);
  try {
    const act = await connect(app, restored, mode, false, callback);
    assert.deepEqual(act('inspect', null), branch);
    assert.deepEqual(through(act, navigation), branch);
    variations(act);
    for (const steps of rules) {
      assert.deepEqual(act('reset', null), start);
      through(act, steps);
    }
    console.log(`${app} ${mode} passed Go rules, branching, navigation and image restoration.`);
  } finally {restored.close();}
}

const [study, directory = process.env.MIRICL_BUILD_DIR ?? '.'] = process.argv.slice(2);
for (const app of study ? [study] : ['gocl', 'goclj']) {
  if (!['gocl', 'goclj'].includes(app)) throw Error(`Unknown Go study ${app}.`);
  for (const mode of ['native', 'hir']) await test(app, mode, directory);
}
