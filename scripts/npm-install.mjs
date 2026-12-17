// Node launcher only. npm owns installation, version ranges and the lock.
import {spawnSync} from 'node:child_process';
import fs from 'node:fs/promises';
import {createRequire} from 'node:module';
import path from 'node:path';

const fields = ['dependencies', 'devDependencies', 'optionalDependencies'];
const installRecord = 'node_modules/.package-lock.json';

export async function readProject(root, file = 'package.json') {
  let text;
  try { text = await fs.readFile(path.join(root, file), 'utf8'); }
  catch (error) { if (error.code === 'ENOENT') return; throw error; }
  try {
    const data = JSON.parse(text);
    if (!data || typeof data !== 'object' || Array.isArray(data)) throw Error('Expected an object.');
    return data;
  } catch (error) {
    // An interrupted install can leave truncated generated metadata.
    // Invalid project declarations and the public lock still need repair
    // by their author, and filesystem errors must remain visible.
    if (file.startsWith('node_modules/')) return;
    throw Error(`Invalid ${file}: ${error.message}`);
  }
}

function npmSemver(cli) {
  try {
    const api = createRequire(cli)('semver');
    if (['Range', 'validRange', 'minVersion', 'satisfies', 'subset'].every(name => typeof api[name] === 'function'))
      return api;
  } catch { /* An executable shim can live outside the actual CLI package. */ }
}

// Use the npm installation on PATH, including its own semver implementation.
// On Windows invoke the CLI beside npm.cmd directly. No project data passes
// through cmd.exe (or a POSIX shell), even for ranges containing <, > or ||.
async function findNpm() {
  const windows = process.platform === 'win32';
  for (const part of (process.env.PATH ?? '').split(path.delimiter)) {
    const dir = windows ? part.replace(/^"(.*)"$/u, '$1') : part;
    if (!dir) continue;
    const bin = path.resolve(dir, windows ? 'npm.cmd' : 'npm');
    let cli;
    try {
      await fs.access(bin, fs.constants.X_OK);
      cli = await fs.realpath(bin);
      if (windows) {
        const base = path.dirname(cli);
        const modules = path.basename(base).toLowerCase() === '.bin' ? '..' : 'node_modules';
        cli = await fs.realpath(path.join(base, modules, 'npm/bin/npm-cli.js'));
      }
    } catch (error) {
      if (['ENOENT', 'ENOTDIR', 'EACCES'].includes(error.code)) continue;
      throw error;
    }
    let semver = npmSemver(cli);
    if (!semver && !windows && path.basename(cli) !== 'npm-cli.js') {
      // Some version managers put a shell wrapper on PATH. Ask that npm
      // where its packages live. Installation still uses the original bin.
      const result = spawnSync(bin, ['root', '--global'], {encoding: 'utf8', timeout: 10000});
      const root = result.stdout?.trim();
      if (result.status === 0 && root && path.isAbsolute(root))
        semver = npmSemver(path.join(root, 'npm/bin/npm-cli.js'));
    }
    if (!semver) throw Error(`Cannot find npm's semver implementation at ${cli}. Check the npm installation on PATH.`);
    return {semver, command: windows ? process.execPath : bin, args: windows ? [cli] : []};
  }
  throw Error('JavaScript dependencies require npm on PATH. Install npm and rerun --prepare-deps.');
}

function install(npm, root, ...args) {
  // Explicit CLI flags also override case-insensitive NPM_CONFIG_* keys on Windows.
  const child = spawnSync(npm.command, [...npm.args, 'install', '--global=false', '--prefix', root,
    '--include=dev', '--package-lock', '--no-audit', '--no-fund', ...args],
    {cwd: root, stdio: 'inherit', windowsHide: true});
  if (child.error) throw child.error;
  if (child.status !== 0) throw Error(`npm install failed (${child.signal ?? child.status}). Rerun --prepare-deps after correcting the problem.`);
}

// Cross products matter for unions of ranges. Pairwise intersection alone
// does not imply a common version for three requirements. Bound the expansion
// and check the actual installed version against every original declaration.
function intersect(semver, name, constraints) {
  let candidates = [''];
  for (const {range, source} of constraints) {
    if (typeof range !== 'string' || !range.trim() || range.length > 256 || !semver.validRange(range))
      throw Error(`${source}: invalid npm version range ${JSON.stringify(range)} for ${name}.`);
    const sets = new semver.Range(range).set;
    if (candidates.length * sets.length > 256) throw Error(`Too many alternative npm versions for ${name}.`);
    candidates = candidates.flatMap(left => sets.map(set => (left + ' ' + set.join(' ')).trim()))
      .filter(range => semver.minVersion(range));
  }
  return candidates.length ? candidates.join(' || ') || '*' : null;
}

function requirements(semver, project, lock, name, declarations) {
  const constraints = [];
  for (const field of fields) if (Object.hasOwn(project?.[field] ?? {}, name))
    constraints.push({source: 'package.json ' + field, range: project[field][name]});
  const existing = constraints[0];
  for (const row of declarations) if (row.version) constraints.push({source: row.source, range: row.version});
  if (!constraints.length) {
    if (name === 'rolldown') return 'latest';
    throw Error(`Missing version for ${name} from ${declarations[0].source}. Declare it in package.json or the ASDF system.`);
  }
  const message = constraints.map(({source, range}) => `${source} (${range})`).join(', ');
  const range = intersect(semver, name, constraints);
  if (!range) throw Error(`Conflicting versions of ${name}: ${message}.`);
  const pinned = lock?.packages?.['node_modules/' + name]?.version;
  const recorded = lock?.packages?.[''];
  // Only an explicit change to the project can supersede an incompatible
  // lock. A stale package entry can match the installed version even when
  // neither satisfies the requirements recorded in that same lock.
  const unchanged = fields.every(field => project?.[field]?.[name] === recorded?.[field]?.[name]);
  if (existing && pinned && (unchanged || semver.satisfies(pinned, existing.range))) {
    if (constraints.some(item => !semver.satisfies(pinned, item.range)))
      throw Error(`Conflicting versions of ${name}: package-lock.json (${pinned}), ${message}. Choose a compatible version explicitly.`);
    return;
  }
  // An ordinary install respects an existing manifest. On a fresh project
  // request a tighter joint range only if the existing one is insufficient.
  if (existing && constraints.every(item => semver.subset(existing.range, item.range))) return;
  return constraints.length === 1 ? constraints[0].range : range;
}

async function installed(root, project, lock) {
  const pinned = lock?.packages?.[''];
  if (!pinned) return false;
  for (const field of fields) {
    const declared = project[field] ?? {}, saved = pinned[field] ?? {};
    if (Object.keys(declared).length !== Object.keys(saved).length ||
        Object.keys(declared).some(name => declared[name] !== saved[name])) return false;
  }
  // The root lock includes optional binaries for every platform. npm's
  // installation record identifies the optional subset installed here.
  const active = (await readProject(root, installRecord))?.packages;
  if (!active) return false;
  for (const [location, spec] of Object.entries(lock.packages)) {
    if (!location.startsWith('node_modules/') || (spec.optional && !Object.hasOwn(active, location))) continue;
    if (location.includes('\\') || location.split('/').includes('..')) throw Error(`Invalid package-lock.json path ${location}.`);
    const actual = await readProject(root, location + '/package.json');
    if (!actual || (!spec.link && actual.version !== spec.version)) {
      // npm can trust this generated record over a damaged package.json.
      // Make it recheck the installed tree against the project's lock.
      await fs.rm(path.join(root, installRecord), {force: true});
      return false;
    }
  }
  return true;
}

export async function installPackages(root, project, packages) {
  const npm = await findNpm();
  const lock = await readProject(root, 'package-lock.json');
  const add = [], tools = [];
  for (const [name, declarations] of packages) {
    const range = requirements(npm.semver, project, lock, name, declarations);
    if (range) (name === 'rolldown' ? tools : add).push(name + '@' + range);
  }
  if (!project) {
    project = {private: true};
    await fs.writeFile(path.join(root, 'package.json'), JSON.stringify(project, null, 2) + '\n', {flag: 'wx'});
  }
  if (add.length) install(npm, root, ...add);
  if (tools.length) install(npm, root, '--save-dev', ...tools);
  if (!add.length && !tools.length && !await installed(root, project, lock)) install(npm, root);
  const current = await readProject(root), saved = await readProject(root, 'package-lock.json');
  for (const [name, declarations] of packages) {
    const actual = await readProject(root, 'node_modules/' + name + '/package.json');
    if (requirements(npm.semver, current, saved, name, declarations) || !actual?.version ||
        actual.version !== saved?.packages?.['node_modules/' + name]?.version)
      throw Error(`Expected a matching project-local installation of ${name}. Check package.json and package-lock.json.`);
  }
}
