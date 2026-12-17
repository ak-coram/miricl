// Shared by the two model adapters and by the browser tests.
import assert from 'node:assert/strict';

export function checkPosition(actual, expect) {
  const {stones, ...fields} = expect;
  for (const [key, value] of Object.entries(fields))
    assert.deepEqual(actual[key], value, `Position ${actual.id}, ${key}`);
  for (const [point, color] of Object.entries(stones ?? {})) {
    const column = 'ABCDEFGHJKLMNOPQRST'.indexOf(point[0]);
    const row = Number(point.slice(1)) - 1;
    const stone = actual.stones ? actual.stones[point] : actual.board[row * actual.size + column];
    assert.equal(stone, color, `Position ${actual.id}, stone at ${point}`);
  }
}

const play = (arg, expect) => ({action: 'play', arg, expect});
const select = (arg, expect) => ({action: 'select', arg, expect});
const size = (arg, expect) => ({action: 'size', arg, expect: {size: arg, ...expect}});
const move = (action, expect) => ({action, expect});
const split = {id: 2, parent: 1, depth: 2, turn: 'B', black: 0, white: 0,
  move: 'A1', stones: {B1: 'B', A1: 'W', A2: '.', C3: '.'}};
const capture = {id: 3, parent: 2, depth: 3, turn: 'W', black: 1, white: 0,
  move: 'A2', stones: {B1: 'B', A1: '.', A2: 'B', C3: '.'}};
const variation = {id: 4, parent: 2, depth: 3, turn: 'W', black: 0, white: 0,
  move: 'C3', stones: {B1: 'B', A1: 'W', A2: '.', C3: 'B'}, count: 5};

export const fork = [
  play('B1', {id: 1, depth: 1, turn: 'W', stones: {B1: 'B'}}),
  play('A1', split),
  play('A2', {...capture, count: 4}),
  move('undo', {...split, children: [3]}),
  play('C3', variation),
];

export const navigation = [
  move('undo', {...split, children: [3, 4]}),
  move('redo', variation),
  select(3, capture),
  move('undo', split),
  move('redo', capture),
  move('next', variation),
  move('previous', capture),
  select(2, split),
  play('C3', variation),
  move('undo', split),
  play('A2', {...capture, count: 5}),
  select(2, {...split, children: [3, 4]}),
  select(4, variation),
  size(13, {id: 0, count: 1, turn: 'B'}),
  play('N13', {id: 1, turn: 'W', stones: {N13: 'B'}}),
  size(19, {id: 0, count: 1, turn: 'B'}),
  play('T19', {id: 1, turn: 'W', stones: {T19: 'B'}}),
  size(13, {id: 1, turn: 'W', stones: {N13: 'B'}}),
  size(9, variation),
];

function line(points, last) {
  const moves = points.split(' ');
  return moves.map((point, i) => play(point, {
    id: i + 1, turn: i % 2 ? 'B' : 'W',
    stones: {[point]: i % 2 ? 'W' : 'B'},
    ...(i + 1 === moves.length && last),
  }));
}

const ko = {id: 9, turn: 'W', black: 1, white: 0, stones: {B2: '.', B3: 'B', C5: '.'}};

// Each line starts on a new 9×9 board. Include counts on rejected plays
// so that adding a hidden child and moving back to the cursor would fail.
export const rules = [
  [
    ...line('B1 H8 A2'),
    play('A1', {id: 3, turn: 'W', count: 4, error: 'suicide', stones: {A1: '.'}}),
    play('B1', {id: 3, turn: 'W', count: 4, error: 'occupied', stones: {B1: 'B'}}),
    play('B2', {id: 4, turn: 'B', count: 5, stones: {B2: 'W'}}),
  ],
  line('B1 A1 B2 A2 A3', {black: 2, white: 0, stones: {A1: '.', A2: '.', A3: 'B'}}),
  // One group touches the new stone twice, then two distinct groups.
  line('A3 A1 C1 A2 H8 B1 B2', {black: 3, stones: {A1: '.', A2: '.', B1: '.', B2: 'B'}}),
  line('A2 A1 B3 B2 C2 H8 B1', {black: 2, stones: {A1: '.', B2: '.', B1: 'B'}}),
  [
    ...line('A2 A3 B1 C3 C2 B4 H8 B2 B3', ko),
    play('B2', {...ko, error: 'ko', count: 10}),
    move('undo', {id: 8, turn: 'B', black: 0, stones: {B2: 'W', B3: '.'}}),
    play('C5', {id: 10, turn: 'W', stones: {B2: 'W', B3: '.', C5: 'B'}}),
    select(9, ko),
    play('B2', {...ko, error: 'ko', count: 11}),
    move('pass', {id: 11, parent: 9, move: 'Pass', turn: 'B', review: false}),
    move('pass', {id: 12, parent: 11, turn: 'W', review: true}),
    play('B2', {id: 13, turn: 'B', review: false, black: 1, white: 1,
      stones: {B2: 'W', B3: '.', C5: '.'}}),
  ],
];
