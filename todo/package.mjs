import {mkdirSync, readFileSync, writeFileSync} from 'node:fs';
import {gzipSync} from 'node:zlib';

// Keep the app readable in View Source and in the page's source panel.
export function build(sources) {
  const scripts = sources.map(source => {
    if (/<\/script/iu.test(source)) throw Error('A Lisp source contains an HTML script end tag.');
    return '<script type="text/x-common-lisp">\n' + source + '</script>';
  });
  const values = {
    SCRIPTS: scripts.join('\n'),
    IMAGE: gzipSync(readFileSync('miricl-interpreter.wasm'), {level: 9}).toString('base64'),
    LOADER: readFileSync('miricl-loader.mjs', 'base64'),
    LICENSE: readFileSync('LICENSE', 'utf8').replaceAll('--', '- -'),
  };
  const page = readFileSync('index.html', 'utf8').replace(/@@([A-Z]+)@@/gu, (marker, key) => {
    if (!Object.hasOwn(values, key)) throw Error('Unknown template marker ' + marker);
    return values[key];
  });
  mkdirSync('build', {recursive: true});
  writeFileSync('build/todo.html', page);
  console.log('Wrote build/todo.html');
}
