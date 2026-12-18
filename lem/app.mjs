import {loadMiricl} from './miricl-loader.mjs';
const status = document.getElementById('status');
const launchButton = document.getElementById('launch');
const container = document.getElementById('lem-desktop');
let firstFrame;
const fail = error => {
  firstFrame?.reject(error);
  globalThis.lemReady = false;
  console.error(error);
  status.textContent = error.message ?? String(error);
  status.className = 'error';
  globalThis.lemFailure = {message: status.textContent, backtrace: error.backtrace};
};
function updateState() {
  const state = container.dataset.lemState;
  if (state === 'failed') fail(new Error('LEM frontend failed; inspect the reported Lisp condition.'));
  if (state === 'stopped') {globalThis.lemReady = false; status.textContent = 'Stopped';}
  if (state === 'closing') {globalThis.lemReady = false; status.textContent = 'Stopping LEM…';}
  if (state === 'closing' || state === 'stopping' || state === 'stopped')
    firstFrame?.reject(new Error('LEM stopped before rendering its first frame.'));
  if (state === 'starting') {
    globalThis.lemReady = false;
    globalThis.lemFailure = undefined;
    status.textContent = 'Starting LEM…';
  }
  if (state === 'ready') {
    firstFrame?.resolve();
    globalThis.lemReady = true;
    status.textContent = 'Ready — physical keyboard input';
    status.className = '';
  }
}
new MutationObserver(updateState).observe(container, {attributes: true, attributeFilter: ['data-lem-state']});

async function waitForFirstFrame() {
  if (globalThis.lemFailure) throw new Error(globalThis.lemFailure.message);
  let timer;
  try {
    await new Promise((resolve, reject) => {
      firstFrame = {resolve, reject};
      timer = setTimeout(() => reject(new Error('LEM did not render its first frame.')), 30000);
      // The editor can render before the startup evaluation returns.
      updateState();
    });
  } finally {
    clearTimeout(timer);
    firstFrame = undefined;
  }
}
document.getElementById('restart').addEventListener('click', () => location.reload());
try {
  const response = await fetch('./miricl-lem.wasm.gz');
  if (!response.ok) throw new Error(`Cannot load LEM (${response.status}).`);
  const app = await loadMiricl(response, {
    onOutput: text => console.log(text), onThreadError: fail,
  });
  globalThis.lem = app;
  if (!app.threads) throw new Error('LEM needs asynchronous Wasm stack switching in this browser.');
  app.evaluate('(setq miricl-compiler:*compile-evaluations* nil) (values)');
  const launch = async () => {
    launchButton.disabled = true;
    globalThis.lemFailure = undefined;
    try {
      await app.evaluateAsync('(lem-browser:start-editor) (values)', {eof: true});
      await waitForFirstFrame();
    } catch (error) {if (!globalThis.lemFailure) fail(error);}
    finally {launchButton.disabled = false;}
  };
  launchButton.addEventListener('click', launch);
  await launch();
} catch (error) {fail(error);}
