// Only these evaluator fields may cross into a queue receipt. In particular,
// request identity, completion and session state belong to the controller.
const record = value => value !== null && typeof value === 'object' && !Array.isArray(value);
export function browserResult(data) {
  if (!record(data) || (data.output === undefined && data.value === undefined && data.error === undefined))
    throw Error('Missing browser result.');
  const result = {};
  function copy(keys, valid) {
    for (const key of keys) {
      if (data[key] === undefined) continue;
      if (!valid(data[key])) throw Error('Invalid browser result field ' + key);
      result[key] = data[key];
    }
  }
  copy(['output', 'value', 'error', 'namespace', 'backtrace', 'trace'], x => typeof x === 'string');
  copy(['incomplete', 'quit', 'aborted'], x => typeof x === 'boolean');
  copy(['exitCode'], Number.isSafeInteger);
  copy(['diagnostic'], record);
  copy(['warnings'], x => Array.isArray(x) && x.every(record));
  // Reject cyclic or excessively nested diagnostic data before publishing.
  JSON.stringify([result.diagnostic, result.warnings]);
  return result;
}

export async function connect(vm, options = {}) {
  if (location.protocol !== 'http:' || location.hostname !== '127.0.0.1') return;
  const config = await fetch('/miricl-mcp-session.json', {cache: 'no-store', redirect: 'error'});
  if (!config.ok) return;
  const {endpoint, versionSource} = await config.json();
  if (typeof endpoint !== 'string' || !/^http:\/\/127\.0\.0\.1:[0-9]+\/[a-f0-9]{32}$/.test(endpoint))
    throw Error('Invalid miricl browser control endpoint.');
  const controller = new AbortController();
  const post = message => fetch(endpoint, {method: 'POST', credentials: 'omit', redirect: 'error',
    headers: {'Content-Type': 'text/plain;charset=UTF-8'},
    body: JSON.stringify(message), signal: controller.signal});
  const key = 'miricl-reload:' + endpoint;
  let token;
  try { token = sessionStorage.getItem(key); } catch { /* Evaluation can work without storage. */ }
  const {language = 'common-lisp', namespace, mode, clojureVersion, image, evaluate = (source, file) =>
    vm.evaluateAsync(source, {source: file && '/' + file, eof: true})} = options;
  const version = (await vm.evaluateAsync(versionSource, {eof: true})).output.trim() || null;
  const bytes = image && new Uint8Array(await crypto.subtle.digest('SHA-256', image));
  const imageId = bytes && Array.from(bytes, b => b.toString(16).padStart(2, '0')).join('');
  const stream = await post({type: 'connect', language, namespace, mode, version, clojureVersion, imageId,
    title: document.title, path: location.pathname, token});
  if (stream.status === 409) {
    console.warn('Another page owns this miricl browser session.');
    return;
  }
  const browserId = stream.headers.get('X-Miricl-Browser');
  if (!stream.ok || !browserId) {
    controller.abort();
    throw Error('Browser control connection refused.');
  }
  if (token) sessionStorage.removeItem(key);

  async function handle({type, browserId: target, id, source, file, token}) {
    if (target !== browserId || typeof id !== 'string' || !id) throw Error('Invalid browser request.');
    let result;
    // The development terminal receives flushed output before the evaluator
    // returns. Keep forwarding it and join it with the unflushed tail.
    const output = [], original = vm.onOutput;
    const forward = text => {output.push(text); original?.(text);};
    try {
      if (type === 'reload' && typeof token === 'string' && token) {
        sessionStorage.setItem(key, token);
        try { location.reload(); }
        catch (error) { sessionStorage.removeItem(key); throw error; }
        return;
      }
      if (type !== 'evaluate' || typeof source !== 'string' ||
          (file !== undefined && typeof file !== 'string')) throw Error('Invalid browser command.');
      vm.onOutput = forward;
      result = browserResult(await evaluate(source, file, id));
    } catch (e) {
      result = {error: e?.message || String(e)};
      for (const key of ['output', 'diagnostic', 'backtrace', 'warnings', 'namespace', 'trace'])
        if (e?.[key] !== undefined) result[key] = e[key];
      try { result = browserResult(result); }
      catch { result = {error: String(result.error)}; }
    } finally { if (vm.onOutput === forward) vm.onOutput = original; }
    if (output.length) result.output = output.join('') + (result.output ?? '');
    const reply = await post({type: 'result', browserId, id, result});
    if (!reply.ok) throw Error('Browser result refused.');
  }

  async function receive() {
    let rest = '';
    for await (const chunk of stream.body.pipeThrough(new TextDecoderStream('utf-8', {fatal: true}))) {
      const lines = chunk.split('\n');
      lines[0] = rest + lines[0];
      rest = lines.pop();
      for (const line of lines) await handle(JSON.parse(line));
    }
  }
  // Never replay a command after a connection loss.
  const close = () => controller.abort();
  addEventListener('pagehide', close, {once: true});
  receive().catch(error => {
    if (!controller.signal.aborted) console.warn('Browser control disconnected.', error);
  }).finally(() => {
    close();
    removeEventListener('pagehide', close);
  });
  return {browserId, close};
}
