// node tests/go-model.mjs [gocl|goclj] [runtime directory]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {HostFilesystem} from '../scripts/host-filesystem.mjs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {checkPosition, fork, navigation, rules} from './go-study.mjs';

const start = {id: 0, parent: null, depth: 0, size: 9, children: [], count: 1,
  blackName: null, whiteName: null, komi: null,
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

function sgf(act) {
  const step = (action, arg = null) => act(action, arg);
  const load = text => step('import', text);
  const save = () => step('export');
  step('reset');
  assert.doesNotMatch(save(), /(?:PB|PW|KM)\[/u);
  assert.deepEqual(load(save()), start);
  checkPosition(load('(;SZ[13]HA[2]AB[aa][mm]AW[ff:gg]PB[Lee \\] \\\\ Kim]PW[黒\\\r\n石\tA]KM[0];W[im])'),
    {size: 13, turn: 'B', move: 'J1', blackName: 'Lee ] \\ Kim', whiteName: '黒石 A', komi: '0',
      stones: {A13: 'B', N1: 'B', F8: 'W', G7: 'W', J1: 'W'}});
  const setup = step('undo');
  checkPosition(setup, {depth: 0, turn: 'W', white: 0, black: 0, stones: {J1: '.'}});
  const handicap = save();
  assert.match(handicap, /PL\[W\]/u);
  for (const token of ['PB[Lee \\] \\\\ Kim]', 'PW[黒石 A]', 'KM[0]'])
    assert.ok(handicap.includes(token), handicap);
  assert.deepEqual(load(handicap), setup);
  checkPosition(step('redo'), {move: 'J1'});
  const large = load('(;GM[1]PL[W]PB[ ]PW[Wei]KM[-0.5];W[sa];B[as])');
  checkPosition(large, {size: 19, turn: 'W', move: 'A1', blackName: null, whiteName: 'Wei',
    komi: '-0.5', stones: {A1: 'B', T19: 'W'}});
  assert.deepEqual(load(save()), large);

  // Whitespace, escaped delimiters and annotation-only nodes cannot
  // change moves. The first variation is the default main line.
  const record = '\ufeff (; FF[4] SZ [9] KM[6.5] C[look \\] (;W[zz\\] ) \\\\] ;B[bi]; C[x];W[ai]\n' +
    '(;B[ah]) (;B[cg](;W[dd])(;W[tt];B[])))';
  checkPosition(load(record), {depth: 3, move: 'A2', black: 1, komi: '6.5', stones: {A1: '.', B1: 'B'}});
  assert.deepEqual(step('size', 19), large);
  step('size', 9);
  checkPosition(step('next'), {move: 'C3', black: 0, stones: {A1: 'W'}});
  checkPosition(step('redo'), {move: 'D6'});
  checkPosition(step('next'), {move: 'Pass', review: false});
  checkPosition(step('redo'), {move: 'Pass', review: true});
  step('undo');
  const middle = step('undo');
  const saved = save();
  for (const token of ['FF[4]', 'GM[1]', 'SZ[9]', 'B[bi]', 'W[ai]', 'B[ah]', 'B[cg]', 'W[]', 'B[]'])
    assert.ok(saved.includes(token), saved);
  step('reset');
  assert.deepEqual(load(saved), middle);
  checkPosition(step('redo'), {move: 'Pass', review: false});
  checkPosition(step('redo'), {move: 'Pass', review: true});
  step('undo');
  step('undo');
  checkPosition(step('previous'), {move: 'A2', black: 1});
  const before = step('inspect');
  const retained = save();
  for (const text of ['', '()', '(;GM[2])', '(;SZ[10])', '(;SZ[9];B[jj])', '(;B[aaaa])',
    '(;KM[NaN])', '(;KM[6.5pts])', '(;KM[.])', '(;KM[1.2.3])', '(;PB[one][two])',
    '(;B[aa]W[bb])', '(;W[bb])', '(;B[aa][bb])', '(;B[aa]B[bb])', '(;C[broken\\])',
    '(;SZ[9];B[aa]', '(;)(;)', '(;);', '(;SZ[9]AB[aa:bb]AW[bb])', '(;AB[ba:aa])',
    '(;SZ[9];B[aa](;W[bb]);W[cc])', '(;SZ[9];B[aa](;W[bb])(;W[aa]))',
    '(;SZ[9];B[bi];W[hh];B[ah];W[ai])', '(;' + ';'.repeat(4096) + ')']) {
    const rejected = load(text);
    assert.ok(rejected.error, 'Expected SGF rejection of ' + text.slice(0, 60));
    assert.deepEqual(rejected, {...before, error: rejected.error});
    assert.equal(save(), retained);
  }
  checkPosition(load('(;SZ[9];B[ii])'), {size: 9, move: 'J1', count: 2});
  checkPosition(step('play', 'D5'), {turn: 'B', stones: {D5: 'W', J1: 'B'}});
}

function promote(act) {
  const step = (action, arg = null) => act(action, arg);
  // The cursor is in the middle variation at two forks. The A9 branch
  // has an independent Redo choice which must survive the edit.
  const selected = step('import', '(;SZ[9](;B[aa](;W[ab])(;W[ac]XP[]))' +
    '(;B[ba](;W[bb])(;W[bc]XC[];B[bf])(;W[bd]))(;B[ca]))');
  checkPosition(selected, {id: 6, move: 'B7', count: 10, children: [7]});
  assert.deepEqual(step('promote'), selected);
  checkPosition(step('undo'), {id: 4, children: [6, 5, 8]});
  checkPosition(step('undo'), {id: 0, children: [4, 1, 9]});
  checkPosition(step('redo'), {id: 4});
  assert.deepEqual(step('redo'), selected);

  const saved = step('export');
  assert.ok(saved.endsWith('(;B[ba](;W[bc]XC[];B[bf])(;W[bb])(;W[bd]))' +
    '(;B[aa](;W[ab])(;W[ac]XP[]))(;B[ca]))'), saved);
  checkPosition(step('import', saved), {move: 'B7', board: selected.board});
  checkPosition(step('next'), {move: 'B8'});
  checkPosition(step('next'), {move: 'B6'});
  checkPosition(step('undo'), {move: 'B9'});
  checkPosition(step('next'), {move: 'A9'});
  checkPosition(step('redo'), {move: 'A7'});
  // Plain SGF readers follow the new main line through the cursor.
  checkPosition(step('import', saved.replaceAll('XC[]', '').replaceAll('XP[]', '')), {move: 'B4'});
}

async function connect(app, vm, mode, fresh, callback) {
  if (app === 'goclj') {
    if (fresh) {
      const mount = new HostFilesystem(vm, 'goclj');
      try {
        const file = 'tests/goclj-model.clj';
        const result = await vm.evaluateClojure(await readFile(file, 'utf8'), {file, mode});
        assert.ok(!result.aborted, result.output);
      } finally {mount.close();}
      assert.equal(vm.clojureFunction('goclj.test/check-persistence!')(), true);
    }
    return vm.clojureFunction('goclj.test/act!');
  }
  if (fresh) {
    vm.mountFile('/model.lisp', await readFile('gocl/model.lisp'));
    vm.mountFile('/sgf.lisp', await readFile('gocl/sgf.lisp'));
    vm.mountFile('/gocl-model.lisp', await readFile('tests/gocl-model.lisp'));
    await vm.evaluateAsync(`(setq miricl-compiler:*compile-evaluations* ${mode === 'native' ? 't' : ':interpreted'})
      (load "/model.lisp") (load "/sgf.lisp") (load "/gocl-model.lisp")`, {eof: true});
  }
  await vm.evaluateAsync('(gocl-test:connect)', {eof: true});
  assert.equal(typeof callback.act, 'function');
  return callback.act;
}

async function test(app, mode, directory) {
  const image = app === 'goclj'
    ? path.join(directory ?? 'build/miriclj/site', 'miriclj-image.wasm.gz')
    : path.join(directory ?? process.env.MIRICL_BUILD_DIR ?? '.', 'miricl.wasm');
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
    sgf(act);
    if (app === 'goclj') promote(act);
    for (const steps of rules) {
      assert.deepEqual(act('reset', null), start);
      through(act, steps);
    }
    console.log(`${app} ${mode} passed Go rules, branching, SGF, navigation and image restoration.`);
  } finally {restored.close();}
}

const [study, directory] = process.argv.slice(2);
for (const app of study ? [study] : ['gocl', 'goclj']) {
  if (!['gocl', 'goclj'].includes(app)) throw Error(`Unknown Go study ${app}.`);
  for (const mode of ['native', 'hir']) await test(app, mode, directory);
}
