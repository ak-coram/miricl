// NW.js runs node-main once in its shared Node context. Keep the editor,
// the filesystem service and the command queue in that context.
const {pathToFileURL} = require('node:url');
const path = require('node:path');

global.mirimacs = (async () => {
  const request = process.env.MIRIMACS_LAUNCH;
  delete process.env.MIRIMACS_LAUNCH;
  if (!request) throw Error('Start mirimacs through its Node launcher.');
  const launch = JSON.parse(request);
  process.chdir(launch.cwd);
  const {desktop} = await import(pathToFileURL(path.resolve(__dirname, '../desktop.mjs')).href);
  return desktop(launch);
})();
