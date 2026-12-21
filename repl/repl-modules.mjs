// A project can supply its own chess.js. Do not replace it or run a second
// copy of the library just to provide the worksheet example.
export async function loadChessExample(session, read) {
  if (session.javascript.modules?.has('chess.js')) return;
  const path = '/examples/chess.mjs';
  session.mountFile(path, await read());
  await session.loadModule('chess.js', path);
}
