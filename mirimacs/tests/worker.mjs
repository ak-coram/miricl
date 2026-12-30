// Run a self-contained test in an isolated Worker, using the packaged
// host and compiler. Check progress independently of the CDP call timeout.
import {setTimeout as delay} from 'node:timers/promises';

export async function runWorker(page, task, params) {
  const source = `const run = ${task.toString()};
    self.onmessage = ({data}) => run(data).then(
      result => postMessage(result), error => postMessage({error: error.message}));`;
  await page.evaluate(`(() => {
    const url = URL.createObjectURL(new Blob([${JSON.stringify(source)}], {type:'text/javascript'}));
    const worker = new Worker(url, {type: 'module'});
    const finish = data => {worker.terminate(); URL.revokeObjectURL(url); window.testResult = data;};
    window.testResult = null;
    worker.onmessage = ({data}) => finish(data);
    worker.onerror = event => finish({error: event.message || 'Worker failed'});
    worker.postMessage({base: location.href, ... ${JSON.stringify(params)}});
  })()`);
  while (true) {
    const result = await page.evaluate('window.testResult');
    if (result !== null) return result;
    await delay(100);
  }
}
