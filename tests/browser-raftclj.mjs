// Exercise the published assets at their Pages subpath and the offline HTML.
import assert from 'node:assert/strict';
import {openBrowser} from './editor-browser.mjs';
import {checkBundle} from './helpers/bundled-app.mjs';

const browser = await openBrowser();
async function paint(url, offline) {
  const page = await browser.open('about:blank');
  try {
    if (offline) {
      await page.command('Network.enable');
      await page.command('Network.emulateNetworkConditions',
        {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
    }
    await page.command('Page.navigate', {url});
    await page.wait('!!globalThis.miriclInterpreter && !!document.querySelector("#wires canvas")', 60000);
    assert.equal(await page.evaluate('document.querySelector("#speed").value'), '0.25');
    await page.evaluate('document.querySelector("#speed").value = "4"');
    await page.wait('!!document.querySelector(".node[data-role=leader]")');
    const canvases = "[...document.querySelectorAll('.replica canvas')]";
    const blank = await page.evaluate(canvases + '[0].toDataURL()');
    // Exercise both the initial paint and an incremental update. The
    // second write must preserve the first cell on all five replicas.
    const columns = [0, 1];
    for (const column of columns) {
      await page.evaluate(`(() => {
        const board = document.querySelector('#board');
        const {x, y, width, height} = board.getBoundingClientRect();
        board.dispatchEvent(new PointerEvent('pointerdown', {
          clientX: x + width * (${column} + 0.5) / 16, clientY: y + height / 32, buttons: 1
        }));
      })()`);
      await page.wait(`(() => {
        const replicas = ${canvases};
        const pictures = replicas.map(canvas => canvas.toDataURL());
        if (pictures.length !== 5 || !pictures.every(pic => pic === pictures[0])) return false;
        const ctx = replicas[0].getContext('2d');
        const pixel = i => ctx.getImageData(i * 4 + 2, 2, 1, 1).data.join();
        return pixel(0) !== pixel(2) && pixel(0) === pixel(${column});
      })()`);
    }
    // Fill the log in batches smaller than the control buffer. Pause before
    // sliding the window so we can inspect pending entries without a race.
    const leader = '.node[data-role=leader] .log';
    const swatch = 'document.querySelector("#palette .selected").style.backgroundColor';
    const firstColor = await page.evaluate(swatch);
    let writes = columns.length;
    async function addWrites(count, state) {
      await page.evaluate(`(() => {
        const board = document.querySelector('#board');
        for (let i = 0; i < ${count}; i++)
          board.dispatchEvent(new KeyboardEvent('keydown', {key: ' '}));
      })()`);
      writes += count;
      await page.wait(`!!document.querySelector('${leader} [title^="#${writes} "][title$="${state}"]')`);
    }
    await addWrites(7, 'applied');
    const committed = writes;
    await page.evaluate('document.querySelector("#pause").click()');
    await addWrites(7, 'pending');
    const colorChange = writes;
    await page.evaluate('document.querySelector("#color-5").click()');
    await addWrites(3, 'pending');
    const checkLog = applied => `row => {
      const tiles = [...row.children];
      return tiles.length === 16 && tiles.every(({title, style}, i) => {
        const index = ${writes} - tiles.length + 1 + i;
        const color = index <= ${colorChange} ? ${JSON.stringify(firstColor)} : ${swatch};
        return title.startsWith('#' + index + ' ') && /term \\d+/.test(title) &&
          (index <= ${applied}
            ? title.endsWith('applied') && style.backgroundColor === color
            : title.endsWith('pending') && !style.backgroundColor && style.borderColor === color);
      });
    }`;
    assert.ok(await page.evaluate(`(${checkLog(committed)})(document.querySelector('${leader}'))`));
    await page.evaluate('document.querySelector("#pause").click()');
    await page.wait(`[...document.querySelectorAll('.node')].every(node =>
      (${checkLog(writes)})(node.querySelector('.log')))`);
    await page.evaluate('document.querySelector("#reset").click()');
    await page.wait(`${canvases}.every(canvas => canvas.toDataURL() === ${JSON.stringify(blank)})`);
    await page.wait(`[...document.querySelectorAll('.log > *')].every(({title, style}) =>
      !title && !style.backgroundColor && !style.borderColor)`);
  } catch (error) {
    throw Error(url + ' ' + await page.evaluate('document.querySelector("#status")?.textContent'), {cause: error});
  } finally {await page.close();}
}

try {
  await checkBundle('raftclj', ['style.css', 'miriclj-image.wasm.gz', 'raftclj.wasm.gz'], paint);
  assert.deepEqual(browser.errors, []);
  console.log('raftclj replicated pixels, advanced the log and reset on the Pages site and offline.');
} finally {await browser.close();}
