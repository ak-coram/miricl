import {config, examples} from './examples.mjs';
import {createReplDebugger} from './repl-debugger.mjs';

const namespace = document.getElementById('namespace');
config.createDebugger = createReplDebugger;
config.createWorker = () => {
  namespace.textContent = '…';
  const worker = new Worker(new URL('./worker.mjs', import.meta.url), {type: 'module'});
  worker.addEventListener('message', ({data}) => {
    if (data.namespace !== undefined) namespace.textContent = data.namespace;
  });
  const post = worker.postMessage.bind(worker);
  worker.postMessage = data => {
    const example = data.type === 'evaluate' && examples.find(item => item.code === data.source);
    post(example ? {...data, file: example.file} : data);
  };
  return worker;
};

const loaded = await Promise.allSettled(examples.map(async example => {
  const url = new URL(example.file, import.meta.url);
  url.search = new URL(import.meta.url).search;
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Could not load ${example.file} (HTTP ${response.status}).`);
  return {...example, code: await response.text()};
}));
examples.length = 0;
for (const result of loaded) {
  if (result.status === 'fulfilled') examples.push(result.value);
  else {
    const message = document.createElement('p');
    message.textContent = result.reason.message;
    document.getElementById('examples').append(message);
  }
}
document.getElementById('source').value = examples[0]?.code ?? '';
await import('./app.mjs');
