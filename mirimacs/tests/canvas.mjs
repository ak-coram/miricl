// node mirimacs/tests/canvas.mjs
import assert from 'node:assert/strict';
import {paintCanvas} from '../canvas.mjs';
import {layout} from '../display.mjs';

const cell = {width: 9.5, height: 24}, columns = 20;
const keyword = 'font-lock-keyword-face', comment = 'font-lock-comment-face';
const frame = {top: 0, lines: ['first', 'a\t😀e\u0301q', 'third', 'last'], tabWidth: 4,
  row: 1, column: 1, mode: 'mode', echo: 'echo', faces: [[], [0, 6, keyword]],
  region: {fromRow: 1, from: 2, toRow: 1, to: 3}};
const rows = frame.lines.length;
const next = (changes, previous) => layout({...frame, ...changes}, columns, rows, previous);

// Capture the text, region and redraw area without requiring a browser.
function paint(view, previous, scale = 2) {
  const dirty = new Set(), text = [], copies = [], regions = [], fills = [];
  const grid = {cell, scale, background: 'bg', text: 'text',
    face: name => name, region: 'region', selected: 'selected'};
  const ctx = {
    canvas: {width: columns * cell.width * scale, height: rows * cell.height * scale},
    save() {}, restore() {}, beginPath() {}, rect() {}, clip() {},
    fillRect(x, y, width, height) {
      if (this.fillStyle?.startsWith('#')) fills.push([x, y, width, this.fillStyle]);
      if (this.fillStyle === grid.region) regions.push([x, y, width]);
      else if (height <= cell.height + 1) dirty.add(Math.round(y / cell.height));
    },
    fillText(piece, x) {text.push([piece, x, this.fillStyle]);},
    drawImage(source, sx, sy, sw, sh, dx, dy, dw, dh) {
      assert.equal(source, this.canvas);
      assert.equal(dw * scale, sw);
      assert.equal(dh * scale, sh);
      copies.push([sy / scale, dy, dh]);
    },
  };
  paintCanvas(ctx, grid, view, previous);
  return {dirty: [...dirty], text, copies, regions, fills};
}

{
  const highlighted = paint(next({faces: [[0, 2, [keyword, '#40e0d0'], 3, 5, [false, '#eeeeee']]]}));
  assert.deepEqual(highlighted.fills, [[0, 0, cell.width * 2, '#40e0d0'],
    [cell.width * 3, 0, cell.width * 2, '#eeeeee']]);
  assert.equal(highlighted.text[0][2], keyword);
  assert.equal(highlighted.text.find(([s]) => s === 'st' || s === 's')?.[2], 'text');
}

const original = next({});
const {regions, text} = paint(original);
assert.deepEqual(regions, [[4 * cell.width, cell.height, 2 * cell.width]]);
assert.deepEqual(text.find(([piece]) => piece === '😀'), ['😀', 4 * cell.width, 'selected']);
assert.deepEqual(text.find(([piece]) => piece === 'e\u0301'), ['e\u0301', 6 * cell.width, keyword]);
assert.deepEqual(text.find(([piece]) => piece === 'q'), ['q', 7 * cell.width, keyword]);
assert.ok(!text.some(([piece]) => piece === frame.mode || piece === frame.echo));
assert.deepEqual(paint(next({column: 2}, original), original).dirty, []);
assert.deepEqual(paint(next({row: 2}, original), original).dirty, []);
assert.deepEqual(paint(next({region: null}, original), original).dirty, [1]);
const restyled = paint(next({faces: [[], [0, 6, comment]]}, original), original);
assert.deepEqual(restyled.dirty, [1]);
assert.ok(restyled.text.some(([, , color]) => color === comment));
assert.deepEqual(paint(next({lines: frame.lines.slice(0, -1)}, original), original).dirty, [rows - 1]);

const shifted = next({top: 1, row: 0, lines: [...frame.lines.slice(1), 'new'],
  faces: frame.faces.slice(1), region: {...frame.region, fromRow: 0, toRow: 0}}, original);
const forward = paint(shifted, original), back = paint(next({}, shifted), shifted);
assert.deepEqual(forward.dirty, [rows - 1]);
assert.deepEqual(forward.copies, [[cell.height, 0, (rows - 1) * cell.height]]);
assert.deepEqual(back.dirty, [0]);
assert.deepEqual(back.copies, [[0, cell.height, (rows - 1) * cell.height]]);
const fractional = paint(shifted, original, 1.1);
assert.deepEqual(fractional.copies, []);
assert.deepEqual(fractional.text, paint(shifted, undefined, 1.1).text);
console.log('mirimacs canvas selection, faces, cursor motion and scrolling passed.');
