// CHROMIUM=chromium node tests/browser-go.mjs gocl|goclj
// The same gestures drive the CLOS view and the Clojure function components.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {checkBundle} from './helpers/bundled-app.mjs';
import {openBrowser} from './editor-browser.mjs';
import {startHost, testPorts, waitFor} from './repl-bridge-fixture.mjs';
import {checkPosition, fork, navigation, rules} from './go-study.mjs';

const app = process.argv[2];
assert.ok(['gocl', 'goclj'].includes(app), 'Expected gocl or goclj');
const clojure = app === 'goclj';
const image = clojure ? 'miriclj-image.wasm.gz' : 'miricl.wasm.gz';
const output = path.join('build', app);
const inPage = (page, fn, ...args) => page.evaluate('(' + fn + ')(...' + JSON.stringify(args) + ')');

// Read the board and the tree users can navigate, including offscreen moves.
function position() {
  const find = selector => document.querySelector(selector);
  const number = id => Number(find('#' + id).textContent);
  const current = find('.tree [data-current="true"]');
  const row = current.parentElement;
  const parent = row.parentElement.closest('li');
  const notice = find('#notice').textContent;
  return {
    id: +current.dataset.id,
    parent: parent ? +parent.querySelector('button').dataset.id : null,
    children: [...row.querySelectorAll(':scope > ul > li > button')].map(button => +button.dataset.id),
    count: document.querySelectorAll('.tree [data-id]').length,
    size: +find('[data-size][data-selected="true"]').dataset.size,
    turn: find('#turn').dataset.color,
    blackName: find('#black-player').textContent, whiteName: find('#white-player').textContent,
    komi: find('#komi').textContent,
    depth: number('move'), black: number('black'), white: number('white'),
    move: current.dataset.pass === 'true' ? 'Pass' : find('.last')?.closest('[data-point]').dataset.point ?? 'Start',
    stones: Object.fromEntries([...document.querySelectorAll('[data-point]')].map(p => [p.dataset.point, p.dataset.stone])),
    review: /review/i.test(notice), error: notice.match(/occupied|suicide|ko/i)?.[0].toLowerCase(),
    displayedTurn: find('#turn').textContent,
  };
}

async function expectPosition(page, expected) {
  // React commits updates asynchronously. Wait for the intended transition,
  // then check all the details against the same snapshot as the model tests.
  const target = Object.fromEntries(['size', 'id', 'depth', 'review']
    .filter(key => key in expected).map(key => [key, expected[key]]));
  target.error = expected.error;
  let actual;
  try {
    await waitFor(async () => {
      actual = await inPage(page, position);
      return Object.entries(target).every(([key, value]) => actual[key] === value);
    }, 'Go position ' + JSON.stringify(target));
  } catch (error) {
    if (actual) checkPosition(actual, expected);
    throw error;
  }
  checkPosition(actual, expected);
  assert.equal(actual.displayedTurn, actual.turn === 'B' ? 'Black to move' : 'White to move');
  assert.equal(Object.keys(actual.stones).length, actual.size ** 2);
  assert.equal(actual.error, expected.error);
  return actual;
}

async function press(page, key) {
  const codes = {Tab: 9, Enter: 13, ' ': 32, ArrowLeft: 37, ArrowUp: 38, ArrowRight: 39, ArrowDown: 40};
  for (const type of ['rawKeyDown', 'keyUp'])
    await page.command('Input.dispatchKeyEvent', {type, key, code: key === ' ' ? 'Space' : key, windowsVirtualKeyCode: codes[key]});
}

async function click(page, selector, touch) {
  const {x, y} = await inPage(page, selector => {
    const target = document.querySelector(selector);
    target.scrollIntoView({block: 'nearest', inline: 'nearest', behavior: 'instant'});
    const box = target.getBoundingClientRect();
    const x = box.x + box.width / 2, y = box.y + box.height / 2;
    if (!target.contains(document.elementFromPoint(x, y))) throw Error('Obscured target ' + selector);
    return {x, y};
  }, selector);
  if (touch) {
    await page.command('Input.dispatchTouchEvent', {type: 'touchStart', touchPoints: [{x, y}]});
    await page.command('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []});
  } else {
    for (const type of ['mousePressed', 'mouseReleased'])
      await page.command('Input.dispatchMouseEvent', {type, button: 'left', x, y, clickCount: 1});
  }
}

async function act(page, {action, arg, expect}, touch = false) {
  if (action === 'previous' || action === 'next') {
    // Redo leaves keyboard focus on its toolbar button. Move it into
    // History before asking the current item for its sibling.
    await page.evaluate('document.querySelector(".tree [data-current]").focus()');
    await press(page, action === 'previous' ? 'ArrowLeft' : 'ArrowRight');
  } else {
    const attribute = {play: 'point', size: 'size', select: 'id'}[action];
    await click(page, attribute ? '[data-' + attribute + '="' + arg + '"]' : '#' + action, touch);
  }
  const state = await expectPosition(page, expect);
  if (action === 'next' || action === 'previous') {
    assert.equal(await page.evaluate('document.activeElement.dataset.id'), String(state.id));
    assert.ok(await page.evaluate('getComputedStyle(document.activeElement).outlineStyle !== "none"'));
  }
  return state;
}

async function keyboardFork(page) {
  const focused = () => page.evaluate('document.activeElement.dataset.point');
  const limit = await page.evaluate('document.querySelectorAll("button:enabled").length + 1');
  for (let i = 0; i < limit && !await focused(); i++) await press(page, 'Tab');
  const point = await focused();
  assert.ok(point, 'Tab should reach the board.');
  const column = 'ABCDEFGHJ'.indexOf(point[0]);
  if (column === 0) await press(page, 'ArrowRight');
  for (let i = 1; i < column; i++) await press(page, 'ArrowLeft');
  for (let i = 1; i < Number(point.slice(1)); i++) await press(page, 'ArrowDown');
  assert.equal(await focused(), 'B1');
  assert.ok(await inPage(page, () => {
    const stops = document.querySelectorAll('[data-point][tabindex="0"]');
    return stops.length === 1 && stops[0] === document.activeElement &&
      getComputedStyle(stops[0].querySelector('rect')).stroke !== 'none';
  }));
  await press(page, 'Enter');
  await expectPosition(page, fork[0].expect);
  await act(page, fork[1]);
  await press(page, 'ArrowLeft');
  assert.equal(await focused(), 'A1', 'Left edge must not wrap to another row.');
  await press(page, 'ArrowUp');
  assert.equal(await focused(), 'A2');
  await press(page, ' ');
  await expectPosition(page, fork[2].expect);
  for (const step of fork.slice(3)) await act(page, step);
}

async function checkLayout(page, mobile) {
  const result = await inPage(page, () => {
    const find = selector => document.querySelector(selector);
    const box = selector => find(selector).getBoundingClientRect();
    const board = box('svg'), tree = box('aside');
    const first = box('[data-point="A1"]'), second = box('[data-point="B1"]');
    const pitch = second.left - first.left;
    const points = [...document.querySelectorAll('[data-point]')];
    return {
      stacked: tree.top >= board.bottom - 1, sideBySide: tree.left >= board.right - 1,
      square: Math.abs(board.width - board.height) <= 1,
      noOverflow: document.documentElement.scrollWidth <= innerWidth,
      hitAreas: pitch > 0 && points.every(point => {
        const {width, height} = point.getBoundingClientRect();
        return Math.min(width, height) >= pitch * .9;
      }),
      coordinateLabels: [...document.querySelectorAll('svg text')].map(text => text.textContent),
      stars: document.querySelectorAll('svg .star').length,
    };
  });
  assert.ok(result.square && result.noOverflow && result.hitAreas, JSON.stringify(result));
  assert.ok(mobile ? result.stacked : result.sideBySide, JSON.stringify(result));
  for (const label of ['A', 'J', '1', '9']) assert.ok(result.coordinateLabels.includes(label));
  assert.ok(!result.coordinateLabels.includes('I') && result.stars >= 5);
}

// A continuation is vertical. A variation starts a new column at the
// same depth, even when an earlier sibling has a subtree of its own.
async function checkHistory(page) {
  await inPage(page, () => {
    const tree = document.querySelector('.tree');
    const panel = tree.getBoundingClientRect();
    const current = tree.querySelector('[data-current="true"]');
    const center = box => (box.left + box.right) / 2;
    for (const button of tree.querySelectorAll('button')) {
      const node = button.parentElement;
      const parent = node.parentElement.closest('li')?.querySelector('button');
      const previous = node.previousElementSibling?.querySelector('button');
      const box = button.getBoundingClientRect();
      const x = center(box), y = (box.top + box.bottom) / 2;
      const check = (valid, issue) => {
        if (!valid) throw Error(`${issue} at ${button.title} (${x}, ${y})`);
      };
      check(button.title && !button.textContent.trim(), 'Expected a stone with a tooltip');
      check(node.classList.contains('path') === node.contains(current), 'Incorrect active path');
      check(box.width > 0 && box.height > 0, 'Empty hit area');
      if (x >= panel.left && x < panel.right && y >= Math.max(0, panel.top) && y < Math.min(innerHeight, panel.bottom))
        check(button.contains(document.elementFromPoint(x, y)), 'Obscured hit area');
      if (!parent) continue;
      check(button.dataset.color === (parent.dataset.color === 'B' ? 'W' : 'B'), 'Incorrect stone color');
      if (previous) {
        const left = previous.getBoundingClientRect();
        check(Math.abs(y - (left.top + left.bottom) / 2) < 1 && box.left >= left.right - 1, 'Misplaced variation');
      } else {
        const above = parent.getBoundingClientRect();
        check(Math.abs(x - center(above)) < 1 && box.top >= above.bottom - 1, 'Misplaced continuation');
      }
    }
  });
}

// Evaluate the actual move-label example from the application guide.
// The first request changes a definition. Only the second requests a redraw.
async function edit(page, host) {
  const readme = await fs.readFile(path.join(app, 'README.org'), 'utf8');
  const blocks = [...readme.matchAll(/^#\+begin_src (?:lisp|clojure)\r?\n([\s\S]*?)^#\+end_src/gmu)];
  const example = blocks.find(([, block]) => block.includes('move-label'))?.[1].trim();
  assert.ok(example, 'Expected documented move-label example for ' + app);
  const redraw = example.match(/^\((?:gocl:redraw|redraw!)\)$/mu)?.[0];
  assert.ok(redraw, 'Expected explicit redraw in ' + app);
  const labels = () => inPage(page, () => [...document.querySelectorAll('.tree button')].map(button => button.title));
  const before = await labels();
  const offset = host.output.length;
  host.child.stdin.write(example.slice(0, example.indexOf(redraw)).trim() + '\n:go-edit-ready\n');
  await waitFor(() => /:go-edit-ready/iu.test(host.output.slice(offset)), 'terminal definition', 30000);
  assert.deepEqual(await labels(), before);
  host.child.stdin.write(redraw + '\n');
  const prefix = clojure ? 'Edited ' : 'At ';
  await waitFor(async () => {
    const after = await labels();
    return ['A2', 'C3'].every(move => after.some(text => text.includes(prefix + move)));
  }, 'terminal redraw of both branches');
  await expectPosition(page, fork.at(-1).expect);
  await checkHistory(page);
}

async function start(page, url, mobile, mode) {
  await page.command('Emulation.setDeviceMetricsOverride',
    {width: mobile ? 390 : 1280, height: 844, mobile, deviceScaleFactor: 1});
  if (mobile) await page.command('Emulation.setTouchEmulationEnabled', {enabled: true, maxTouchPoints: 1});
  await page.command('Network.enable');
  if (mode === 'offline') await setOffline(page, true);
  await page.command('Page.navigate', {url});
  try {
    await page.wait('!!document.querySelector("main#app .tree [data-current]") || ' +
      '(document.querySelector("main#app")?.childElementCount === 0 && !!document.querySelector("main#app").textContent)', 120000);
    assert.ok(await page.evaluate('!!globalThis.miriclInterpreter && !!document.querySelector(".tree")'),
      'Expected a running study.');
  } catch (error) {
    throw new Error(await page.evaluate('document.getElementById("app")?.textContent.slice(-1024)'), {cause: error});
  }
  // Give the committed board one paint before measuring its hit targets.
  const ready = await inPage(page, () => new Promise(resolve =>
    requestAnimationFrame(() => requestAnimationFrame(() => resolve(Math.round(performance.now()))))));
  await expectPosition(page, {size: 9, id: 0, depth: 0, count: 1, turn: 'B', black: 0, white: 0});
  if (clojure) assert.ok(await page.evaluate('document.querySelector("#promote").disabled'));
  await checkLayout(page, mobile);
  console.log(app, mode, mobile ? 'mobile' : 'desktop', 'board visible after', ready, 'ms');
}

function setOffline(page, offline) {
  return page.command('Network.emulateNetworkConditions',
    {offline, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
}

async function checkComponents(page, host) {
  await act(page, {action: 'size', arg: 19, expect: {size: 19, id: 0}});
  await act(page, fork[0]);
  await page.evaluate('globalThis.intersectionEvents = []');
  const events = () => page.evaluate('intersectionEvents.splice(0)');
  host.child.stdin.write(await fs.readFile('tests/gocl-components.lisp', 'utf8') + '\n');
  await page.wait('!!document.querySelector("svg [data-edited] .grid")', 30000);
  await expectPosition(page, fork[0].expect);
  const redraw = await events();
  assert.equal(new Set(redraw.filter(([e]) => e === 'update').map(([, p]) => p)).size, 361);
  assert.ok(redraw.every(([e]) => e === 'render' || e === 'update'), 'Redraw kept existing peers');

  await act(page, fork[1]);
  const move = await events();
  for (const phase of ['render', 'update'])
    assert.deepEqual([...new Set(move.filter(([e]) => e === phase).map(([, p]) => p))].sort(), [0, 1]);
  await act(page, {action: 'size', arg: 13, expect: {size: 13, id: 0}});
  const resize = await events();
  assert.equal(resize.filter(([e]) => e === 'unmount').length, 361);
  assert.equal(resize.filter(([e]) => e === 'mount').length, 169);
}

async function development(browser) {
  const launcher = path.join('build/launchers', clojure ? 'miriclj' : 'miricl');
  const downloads = page => inPage(page, () => performance.getEntriesByType('resource')
    .filter(entry => entry.name.startsWith(location.origin + '/')).map(entry => new URL(entry.name).pathname));
  const host = process.env.MIRICL_TEST_REPL
    ? await startHost('node', process.env.MIRICL_TEST_REPL, 'dev-server', app)
    : await startHost('launcher', launcher, 'dev-server', app);
  const base = 'http://127.0.0.1:' + testPorts.http;
  try {
    // Serve the production bundle in place, before Pages packaging.
    const local = await browser.open('about:blank');
    try {
      await start(local, base + '/index.html', false, 'local bundle');
      const paths = await downloads(local);
      assert.ok(paths.includes('/' + image));
      assert.ok(paths.includes('/study.wasm.gz'));
      for (const step of fork) await act(local, step);
    } finally {await local.close();}
    const page = await browser.open('about:blank');
    try {
      const dev = base + '/dev.html' + (testPorts.websocket === 4006 ? '' : '?ws=' + testPorts.websocket);
      await start(page, dev, false, 'terminal');
      const paths = await downloads(page);
      assert.ok(paths.includes('/' + image));
      if (!clojure) {
        assert.ok(paths.includes('/miricl-asdf.wasm.gz'));
        assert.ok(!paths.includes('/__miricl__/fs/read/miricl-asdf.wasm'));
      }
      for (const step of fork) await act(page, step);
      await edit(page, host);
      for (const step of navigation) {
        if (step.action === 'size') break;
        await act(page, step);
      }
      if (clojure) await promote(page, false);
      else await checkComponents(page, host);
      // A failure after connecting must close the bridge and show the error.
      const source = clojure ? 'src/goclj/app.clj' : 'dev.lisp';
      await page.command('Network.setBlockedURLs', {urls: ['*/' + source]});
      await page.command('Page.reload', {ignoreCache: true});
      await page.wait('document.querySelector("#app")?.textContent.includes("' + source + '")', 30000);
      assert.ok(await page.evaluate('!globalThis.miriclInterpreter && !document.querySelector("[data-miricl-status]")'));
    } finally {await page.close();}
  } catch (error) {
    throw new Error(host.output.slice(-1024) + host.diagnostics.slice(-1024), {cause: error});
  } finally {await host.close();}
}

async function unmount(page) {
  await inPage(page, async clj => {
    if (clj) await miriclInterpreter.clojureFunction('goclj.app/unmount!')();
    else await miriclInterpreter.evaluateAsync('(gocl:unmount)', {eof: true});
  }, clojure);
  assert.equal(await page.evaluate('document.getElementById("app").childElementCount'), 0);
}

async function mount(page) {
  await inPage(page, async clj => {
    if (clj) await miriclInterpreter.clojureFunction('goclj.app/mount!')(document.getElementById('app'));
    else await miriclInterpreter.evaluateAsync('(gocl:mount)', {eof: true});
  }, clojure);
  await page.wait('document.querySelectorAll("#app .tree [data-current]").length === 1');
}

async function restore(page) {
  const previous = await inPage(page, position);
  const loader = await fs.readFile(path.join(output, 'site/miricl-loader.mjs'), 'base64');
  await unmount(page);
  const replaced = await inPage(page, async loader => {
    const {loadMiricl} = await import('data:text/javascript;base64,' + loader);
    const old = globalThis.miriclInterpreter;
    const saved = old.saveImage();
    old.close();
    globalThis.miriclInterpreter = await loadMiricl(saved);
    return old !== globalThis.miriclInterpreter;
  }, loader);
  assert.equal(replaced, true, 'Restore should instantiate a new VM.');
  await mount(page);
  await expectPosition(page, previous);
}

async function remount(page, touch) {
  await unmount(page);
  await mount(page);
  const branch = fork.at(-1).expect;
  await expectPosition(page, branch);
  if (clojure) await inPage(page, () => {
    const revision = miriclInterpreter.clojureFunction('goclj.app/revision');
    const initial = Number(revision());
    let calls = 0;
    const stop = miriclInterpreter.clojureFunction('goclj.app/subscribe')(() => {calls++;});
    globalThis.probe = {stop, read: () => [Number(revision()) - initial, calls]};
  });
  await act(page, {action: 'play', arg: 'C3', expect: {...branch, error: 'occupied'}}, touch);
  if (clojure) assert.deepEqual(await page.evaluate('probe.read()'), [0, 0]);
  await act(page, navigation[0], touch);
  if (clojure) assert.deepEqual(await page.evaluate('probe.stop(); probe.read()'), [1, 1]);
  await act(page, navigation[1], touch);
  if (clojure) {
    assert.deepEqual(await page.evaluate('probe.read()'), [2, 1]);
    await page.evaluate('delete globalThis.probe');
  }
}

async function checkRules(page, touch) {
  for (const sequence of rules) {
    await page.reload();
    await page.wait('!!document.querySelector(".tree [data-current]")');
    let before = await expectPosition(page, {size: 9, count: 1, id: 0});
    for (const step of sequence) {
      const after = await act(page, step, touch);
      if (step.expect.error) assert.deepEqual(after, {...before, error: step.expect.error});
      before = after;
    }
  }
}

async function checkScrolledCursor(page, axis) {
  const visible = await inPage(page, axis => {
    const panel = document.querySelector('.tree');
    const box = panel.getBoundingClientRect();
    const cursor = panel.querySelector('[data-current]').getBoundingClientRect();
    return panel[axis] > 0 && document.documentElement.scrollWidth <= innerWidth &&
      cursor.top >= box.top - 1 && cursor.bottom <= box.top + panel.clientHeight + 1 &&
      cursor.left >= box.left - 1 && cursor.right <= box.left + panel.clientWidth + 1;
  }, axis);
  assert.ok(visible, 'History must keep the cursor visible via ' + axis);
}

async function longBranch(page, touch) {
  const before = await inPage(page, position);
  const steps = await inPage(page, () => Math.ceil(document.querySelector('.tree').clientHeight /
    document.querySelector('.tree button').offsetHeight) + 8);
  assert.ok(Number.isInteger(steps) && steps < 128, 'Expected visible history controls.');
  for (let i = 1; i <= steps; i++) {
    await act(page, {action: 'pass', expect: {depth: before.depth + i, count: before.count + i,
      review: i >= 2, turn: i % 2 ? 'B' : 'W', move: 'Pass', stones: before.stones}}, touch);
  }
  await checkScrolledCursor(page, 'scrollTop');
  await act(page, {action: 'play', arg: 'F5', expect: {depth: before.depth + steps + 1, review: false, move: 'F5'}}, touch);
  await checkHistory(page);
  const count = before.count + steps + 1;
  await act(page, {action: 'select', arg: 3, expect: {...fork[2].expect, count}}, touch);
  // Split the earlier branch. Its two continuations must coexist with
  // the pass sequence at the same depth in the C3 branch.
  await act(page, {action: 'play', arg: 'D4', expect: {parent: 3, depth: 4, move: 'D4'}}, touch);
  await act(page, {action: 'undo', expect: {id: 3, count: count + 1}}, touch);
  await act(page, {action: 'play', arg: 'C4', expect: {parent: 3, depth: 4, move: 'C4', count: count + 2}}, touch);
  await checkHistory(page);
}

async function wideFork(page, touch) {
  // Every point in the upper half is a legal alternative to A2 and C3.
  const moves = await inPage(page, () => {
    const panel = document.querySelector('.tree');
    const columns = Math.ceil(panel.clientWidth / panel.querySelector('button').offsetWidth);
    return [...document.querySelectorAll('[data-point]')].map(p => p.dataset.point)
      .filter(move => Number(move.slice(1)) > 4).slice(0, columns + 1);
  });
  for (const move of moves) {
    await act(page, {action: 'select', arg: 2, expect: {id: 2}}, touch);
    await act(page, {action: 'play', arg: move, expect: {parent: 2, depth: 3, move}}, touch);
  }
  await checkScrolledCursor(page, 'scrollLeft');
  await checkHistory(page);
}

async function promote(page, touch) {
  const before = await inPage(page, position);
  checkPosition(before, fork.at(-1).expect);
  assert.ok(await page.evaluate('!document.querySelector("#promote").disabled'));
  await click(page, '#promote', touch);
  await page.wait('document.querySelector("#promote").disabled');
  assert.deepEqual(await inPage(page, position), before);
  assert.deepEqual(await inPage(page, () =>
    [...document.querySelectorAll('.tree [data-id]')].map(button => +button.dataset.id)), [0, 1, 2, 4, 3]);
  await checkHistory(page);
}

async function sgfFiles(page, touch) {
  const directory = await fs.mkdtemp(path.join(os.tmpdir(), app + '-sgf-'));
  const download = async name => {
    // Chromium can create game.sgf before the download has finished.
    const previous = page.lastDownload?.guid;
    await click(page, '#export-sgf', touch);
    await waitFor(() => page.lastDownload?.guid !== previous, 'SGF download');
    assert.equal(page.lastDownload.state, 'completed', 'SGF download');
    const saved = path.join(directory, name);
    await fs.rename(path.join(directory, 'game.sgf'), saved);
    return saved;
  };
  try {
    const branch = await inPage(page, position);
    checkPosition(branch, {blackName: 'Black', whiteName: 'White', komi: '—'});
    await page.command('Browser.setDownloadBehavior', {behavior: 'allow', downloadPath: directory, eventsEnabled: true});
    const saved = await download('original.sgf');
    const text = await fs.readFile(saved, 'utf8');
    for (const token of ['SZ[9]', 'B[bi]', 'W[ai]', 'B[ah]', 'B[cg]'])
      assert.ok(text.includes(token), text);
    let promoted;
    if (clojure) {
      await promote(page, touch);
      promoted = await download('promoted.sgf');
      const current = await fs.readFile(promoted, 'utf8');
      assert.ok(current.endsWith('(;B[cg]XC[])(;B[ah]))'), current);
    }

    // Intercept the picker click, then supply real files through Chromium.
    await inPage(page, () => {
      document.querySelector('#sgf-file').addEventListener('click', event => {
        event.preventDefault();
        event.target.dataset.opened = 'yes';
      }, {once: true});
    });
    await click(page, '#load-sgf', touch);
    const {result: input} = await page.command('Runtime.evaluate',
      {expression: 'document.querySelector("#sgf-file[data-opened]")'});
    assert.ok(input.objectId, 'Load SGF should open the file picker.');
    const load = file => page.command('DOM.setFileInputFiles', {objectId: input.objectId, files: [file]});
    const bad = path.join(directory, 'broken.sgf');
    await fs.writeFile(bad, '(;SZ[9];B[aa](;W[bb])(;W[aa]))');
    await load(bad);
    await page.wait('/cannot load sgf/i.test(document.querySelector("#notice").textContent)');
    assert.deepEqual(await inPage(page, position), {...branch, error: 'occupied'});

    const other = path.join(directory, 'study.sgf');
    const pairs = 100;
    const whiteName = 'VeryLongName'.repeat(12);
    await fs.writeFile(other, '(;SZ[9]AB[aa][ii]PL[W]C[example]PB[石 \\] 黒]PW[' +
      whiteName + ']KM[6.5];W[ia]' +
      ';B[];W[tt]'.repeat(pairs) + ')');
    await load(other);
    await expectPosition(page, {depth: 1 + 2 * pairs, review: true, turn: 'B',
      blackName: '石 ] 黒', whiteName, komi: '6.5',
      move: 'Pass', stones: {A9: 'B', J1: 'B', J9: 'W'}});
    assert.ok(await page.evaluate('document.documentElement.scrollWidth <= innerWidth'));
    assert.ok((await page.evaluate('document.querySelector("#white-player").title')).includes(whiteName));
    assert.match(await page.evaluate('document.querySelector("#notice").textContent'), /omitted/i);
    await checkScrolledCursor(page, 'scrollTop');
    const zero = path.join(directory, 'zero.sgf');
    await fs.writeFile(zero, '(;SZ[9]PB[Lee]KM[0];B[aa])');
    await load(zero);
    await expectPosition(page, {depth: 1, move: 'A9', blackName: 'Lee', whiteName: 'White', komi: '0'});
    if (clojure) {
      await load(promoted);
      // SGF import allocates IDs in file order. C3 now precedes A2.
      await expectPosition(page, {...branch, id: 3});
      assert.ok(await page.evaluate('document.querySelector("#promote").disabled'));
      await act(page, {action: 'next', expect: {...fork[2].expect, id: 4, count: 5}}, touch);
      await act(page, navigation[0], touch);
    }
    await load(saved);
    await expectPosition(page, branch);
    await act(page, navigation[0], touch);
    await load(saved);
    await expectPosition(page, branch);
    await checkHistory(page);
  } finally {
    await page.command('Browser.setDownloadBehavior', {behavior: 'default'});
    await fs.rm(directory, {force: true, recursive: true, maxRetries: 5, retryDelay: 100});
  }
}

async function production(browser, url, touch) {
  const page = await browser.open('about:blank');
  try {
    await start(page, url, touch, touch ? 'offline' : 'site');
    // From here on even the HTTP build has no working server connection.
    if (!touch) await setOffline(page, true);
    if (touch) {
      for (const step of fork) await act(page, step, true);
    } else await keyboardFork(page);
    await checkHistory(page);
    console.log(app, touch ? 'offline touch' : 'desktop keyboard and mouse', 'completed the fork.');
    if (process.env.MIRICL_GO_SCREENSHOTS) {
      const {data} = await page.command('Page.captureScreenshot', {format: 'png'});
      const name = app + (touch ? '-mobile-fork.png' : '-fork.png');
      await fs.writeFile(path.join(process.env.MIRICL_GO_SCREENSHOTS, name), data, 'base64');
    }

    await sgfFiles(page, touch);
    // Both mounts must handle new commits. The subsequent image save
    // rejects any retained JavaScript callback, including stale watches.
    await remount(page, touch);
    await remount(page, touch);
    assert.match(await page.evaluate('document.querySelector(".tree [data-current]").title'), /3.*Black.*C3/u);
    await restore(page);
    for (const step of navigation) await act(page, step, touch);
    // Keep sibling choice, cursor focus and keyboard navigation in sync.
    const branch = fork.at(-1).expect;
    await act(page, {action: 'select', arg: branch.id, expect: branch}, touch);
    for (const [key, expect] of [['ArrowUp', navigation[0].expect], ['ArrowDown', branch]]) {
      await press(page, key);
      await expectPosition(page, expect);
      assert.equal(await page.evaluate('document.activeElement.dataset.id'), String(expect.id));
    }
    await longBranch(page, touch);
    await wideFork(page, touch);
    if (!touch) await setOffline(page, false);
    await checkRules(page, touch);
  } finally {await page.close();}
}

const browser = await openBrowser();
try {
  await development(browser);
  await checkBundle(app, ['go.css', 'study.wasm.gz', image],
    (url, offline) => production(browser, url, offline));
  assert.deepEqual(browser.errors, []);
  console.log(app, 'terminal redraw, desktop, offline touch, SGF, variations and restoration passed.');
} finally {await browser.close();}
