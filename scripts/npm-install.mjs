import fs from 'node:fs/promises';
import Arborist from '@npmcli/arborist';
import semver from 'semver';
import path from 'node:path';

const fields = ['dependencies', 'devDependencies', 'optionalDependencies'];
const installRecord = 'node_modules/.package-lock.json';

export async function readProject(root, file = 'package.json', generated = false) {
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
    if (generated || file.startsWith('node_modules/')) return;
    throw Error(`Invalid ${file}: ${error.message}`);
  }
}

// Cross products matter for unions of ranges. Pairwise intersection alone
// does not imply a common version for three requirements. Bound the expansion
// and check the actual installed version against every original declaration.
function intersect(name, constraints) {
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

function requirements(project, lock, name, declarations) {
  const constraints = [];
  for (const field of fields) if (Object.hasOwn(project?.[field] ?? {}, name))
    constraints.push({source: 'package.json ' + field, range: project[field][name]});
  for (const row of declarations) if (row.version) constraints.push({source: row.source, range: row.version});
  if (!constraints.length) {
    if (name === 'rolldown') return '*';
    throw Error(`Missing version for ${name} from ${declarations[0].source}. Declare it in package.json or the ASDF system.`);
  }
  const message = constraints.map(({source, range}) => `${source} (${range})`).join(', ');
  const range = intersect(name, constraints);
  if (!range) throw Error(`Conflicting versions of ${name}: ${message}.`);
  const pinned = lock?.packages?.['node_modules/' + name]?.version;
  const recorded = lock?.packages?.[''];
  const requested = constraints.find(item =>
    constraints.every(other => item.range === other.range || semver.subset(item.range, other.range)))?.range ?? range;
  if (pinned && fields.some(field => recorded?.[field]?.[name] === requested) &&
      constraints.some(item => !semver.satisfies(pinned, item.range)))
    throw Error(`Conflicting versions of ${name}: package-lock.json (${pinned}), ${message}.`);
  return requested;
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

// The generated manifest belongs to the selected application. Keep the
// user's package.json and any unrelated npm installation untouched.
export async function installPackages(directory, project, packages, update) {
  const lock = await readProject(directory, 'package-lock.json');
  const manifest = {private: true};
  for (const field of fields) {
    if (!project?.[field]) continue;
    if (typeof project[field] !== 'object' || Array.isArray(project[field]))
      throw Error(`Invalid package.json ${field}.`);
    manifest[field] = {...project[field]};
  }
  const choices = new Map();
  for (const [name, declarations] of packages) {
    const range = requirements(project, update ? undefined : lock, name, declarations);
    const field = fields.find(key => Object.hasOwn(manifest[key] ?? {}, name)) ??
      (name === 'rolldown' ? 'devDependencies' : 'dependencies');
    (manifest[field] ??= {})[name] = range;
    choices.set(name, range);
  }
  const previous = await readProject(directory, 'package.json', true);
  if (JSON.stringify(previous) !== JSON.stringify(manifest)) {
    await fs.mkdir(directory, {recursive: true});
    await fs.writeFile(path.join(directory, 'package.json'), JSON.stringify(manifest, null, 2) + '\n');
  }
  async function matches(saved) {
    for (const [name, range] of choices) {
      const actual = await readProject(directory, 'node_modules/' + name + '/package.json');
      const pinned = saved?.packages?.['node_modules/' + name];
      if (!actual?.version || actual.name !== name || actual.version !== pinned?.version || pinned.link ||
          !semver.satisfies(actual.version, range) ||
          packages.get(name).some(row => row.version && !semver.satisfies(actual.version, row.version))) return false;
    }
    return true;
  }
  if (!update && await installed(directory, manifest, lock) && await matches(lock)) return;

  // No npmrc discovery, project extensions, lifecycle scripts or git preparation.
  const arb = new Arborist({path: directory, audit: false, ignoreScripts: true, ignoreExtension: true,
    allowGit: 'none', offline: /^true$/iu.test(process.env.npm_config_offline ?? process.env.NPM_CONFIG_OFFLINE)});
  const ideal = await arb.buildIdealTree({update});
  for (const [name, declarations] of packages) {
    const selected = ideal.children.get(name);
    if (!selected || selected.isLink || selected.inert || selected.packageName !== name ||
        !semver.satisfies(selected.version, choices.get(name)) ||
        declarations.some(row => row.version && !semver.satisfies(selected.version, row.version)))
      throw Error(`No compatible project-local version of ${name} for ${declarations.map(row => row.source).join(', ')}.`);
  }
  await arb.reify({save: !update});
  if (!await matches(await readProject(directory, 'package-lock.json')))
    throw Error(`Expected a matching project-local installation. Check ${directory}/package-lock.json.`);
}
