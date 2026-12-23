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
    const before = await page.evaluate('document.querySelector(".replica canvas").toDataURL()');
    await page.evaluate(`(() => {
      const board = document.querySelector('#board');
      const {x, y} = board.getBoundingClientRect();
      board.dispatchEvent(new PointerEvent('pointerdown', {clientX: x + 10, clientY: y + 10, buttons: 1}));
    })()`);
    await page.wait(`(() => {
      const pictures = [...document.querySelectorAll('.replica canvas')].map(c => c.toDataURL());
      return pictures.length === 5 && pictures[0] !== ${JSON.stringify(before)} &&
        pictures.every(picture => picture === pictures[0]);
    })()`);
  } catch (error) {
    throw Error(url + ' ' + await page.evaluate('document.querySelector("#status")?.textContent'), {cause: error});
  } finally {await page.close();}
}

try {
  await checkBundle('raftclj', ['style.css', 'miriclj-image.wasm.gz', 'raftclj.wasm.gz'], paint);
  assert.deepEqual(browser.errors, []);
  console.log('raftclj replicated a pixel on the Pages site and offline.');
} finally {await browser.close();}
