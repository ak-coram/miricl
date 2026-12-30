import {readFileSync} from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {openBrowser} from '../../../tests/editor-browser.mjs';
import {roundtrip} from './roundtrip.mjs';
import {testAnalysis} from './analysis.mjs';
import {testReferences} from '../lsp-references.mjs';

const [host = 'node', library = 'miriclj-lsp.wasm'] = process.argv.slice(2);
const read = (file, encoding) => readFileSync(new URL(file, import.meta.url), encoding);
const fixture = file => read('fixtures/' + file + '.clj', 'utf8').replace(/\r?\n/g, '\r\n');
const files = {
  connect: read('../../../repl/connect.lisp', 'utf8'),
  secondClient: read('fixtures/second-client.lisp', 'utf8'),
  lint: fixture('lint'), clear: fixture('clear'), incomplete: fixture('incomplete'),
  readerError: fixture('reader-error'), oddMap: fixture('odd-map'),
  analysis: fixture('analysis'), analysisClear: fixture('analysis-clear'),
  undefinedCalls: fixture('undefined'), definedCalls: fixture('defined'),
  pending: fixture('pending'), missingInOther: fixture('missing-in-other'), modules: fixture('modules'),
  region: fixture('region'), head: fixture('head'), tail: fixture('tail'),
  shadow: fixture('shadow'), identity: fixture('identity'),
  duplicate: fixture('duplicate'), repaired: fixture('repaired'),
  setup: read('fixtures/setup.lisp', 'utf8'), check: read('fixtures/check.lisp', 'utf8'),
  loaded: fixture('loaded'), recorded: fixture('recorded'), unreadable: fixture('unreadable'),
  saved: fixture('on-disk'), savedNs: fixture('recorded-on-disk'),
  caller: fixture('caller'), alternate: fixture('alternate'), other: fixture('other'),
  values: fixture('values'), valueMacro: fixture('value-macro'), valueProvider: fixture('value-provider'),
  valueReady: fixture('value-ready'), declared: fixture('declared'),
  installMacro: read('fixtures/install-macro.lisp', 'utf8'),
  completion: fixture('completion'), completionProvider: fixture('completion-provider'),
  references: fixture('references'), referenceProvider: fixture('reference-provider'),
};
const site = process.env.MIRICLJ_TEST_SITE ? pathToFileURL(path.resolve(process.env.MIRICLJ_TEST_SITE) + path.sep)
  : new URL('../../../build/miriclj/site/', import.meta.url);
const image = read(new URL('miriclj-image.wasm.gz', site));
const loader = new URL('miricl-loader.mjs', site);
const lsp = readFileSync(library);
const cases = [[false, 'utf-16'], [true, 'utf-8'], [true, 'utf-32']];

if (host === 'node') {
  const {loadMiricl} = await import(loader);
  for (const args of cases)
    console.log(await roundtrip(loadMiricl, image, lsp, files, ...args, testAnalysis, testReferences));
} else if (host === 'browser') {
  const browser = await openBrowser();
  try {
    const page = await browser.open('about:blank');
    const url = file => 'data:text/javascript;base64,' + read(file).toString('base64');
    await page.evaluate(`(async () => {
      const {loadMiricl} = await import('${url(loader)}');
      const {roundtrip} = await import('${url('roundtrip.mjs')}');
      const {testAnalysis} = await import('${url('analysis.mjs')}');
      const {testReferences} = await import('${url('../lsp-references.mjs')}');
      const image = Uint8Array.fromBase64('${image.toString('base64')}');
      const lsp = Uint8Array.fromBase64('${lsp.toString('base64')}');
      globalThis.run = args =>
        roundtrip(loadMiricl, image, lsp, ${JSON.stringify(files)}, ...args, testAnalysis, testReferences);
    })()`);
    for (const args of cases) console.log(await page.evaluate('run(' + JSON.stringify(args) + ')'));
    if (browser.errors.length) throw Error(JSON.stringify(browser.errors).slice(0, 500));
  } finally {await browser.close();}
} else throw Error('Expected node or browser.');
