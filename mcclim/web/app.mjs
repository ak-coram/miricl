import {loadMiricl} from './miricl-loader.mjs';

const status = document.getElementById('status');
const examples = document.getElementById('examples');
const fail = error => {
  console.error(error);
  status.textContent = error.message ?? String(error);
  status.className = 'error';
};
document.getElementById('restart').addEventListener('click', () => location.reload());
try {
  const [app, source] = await Promise.all([
    loadMiricl('./miricl-mcclim.wasm.gz', {onOutput: text => console.log(text), onThreadError: fail}),
    fetch('./startup.lisp', {cache: 'no-cache'}),
  ]);
  globalThis.mcclim = app;
  app.evaluate('(setq miricl-compiler:*compile-evaluations* nil) (values)');
  if (!source.ok) throw new Error(`Cannot load the launcher (${source.status}).`);
  app.mountFile('/startup.lisp', await source.text());
  await app.evaluateAsync('(load "/startup.lisp" :verbose nil) (values)', {eof:true});
  const launch = async () => {
    examples.disabled = true;
    try {
      await app.evaluateAsync('(mcclim-browser::start-demo)', {eof:true});
      status.textContent = 'Ready';
      status.className = '';
    } catch (error) {fail(error);}
    finally {examples.disabled = false;}
  };
  examples.addEventListener('click', launch);
  await launch();
} catch (error) {fail(error);}
