'use strict';

// Merge the per-platform metadata from the build jobs into one manifest.  The
// extension reads this file to choose the server for its platform, so the URLs
// must point at the release the assets are attached to and the checksums must
// be the ones the build jobs computed.
//
// `assets` is the compiler and `morko` the package manager: one release ships
// both binaries of the same version (design D10).  The compiler section stays
// under `assets` so existing extension readers keep working after the command
// itself is renamed to `marran`; `morko` sits next to it.

const fs = require('fs');
const path = require('path');

const [directory, version, commit, channel, assetTag] = process.argv.slice(2);
const repository = process.env.GITHUB_REPOSITORY;

if (!directory || !version || !channel || !assetTag || !repository) {
  console.error(
    'usage: GITHUB_REPOSITORY=owner/repo make-server-manifest.js <dir> <version> <commit> <channel> <asset-tag>',
  );
  process.exit(2);
}

const sections = { marran: {}, morko: {} };
for (const name of fs.readdirSync(directory)) {
  if (!name.endsWith('.json') || name === 'server-manifest.json') continue;
  const metadata = JSON.parse(fs.readFileSync(path.join(directory, name), 'utf8'));
  if (!metadata.target || !metadata.file || !metadata.sha256) {
    throw new Error(`invalid server metadata: ${name}`);
  }
  const kind = metadata.kind ?? 'marran';
  if (!sections[kind]) {
    throw new Error(`unknown kind \`${kind}\` in ${name}`);
  }
  sections[kind][metadata.target] = {
    name: metadata.file,
    url: `https://github.com/${repository}/releases/download/${encodeURIComponent(assetTag)}/${encodeURIComponent(metadata.file)}`,
    sha256: metadata.sha256,
    size: metadata.size,
  };
}

const targets = Object.keys(sections.marran).sort();
if (targets.length === 0) {
  throw new Error('no server assets were found');
}
// A release is one version of both binaries, so a platform that has the
// compiler has the package manager too: a missing half is a broken build, not
// an older release to be described truthfully.
for (const target of targets) {
  if (!sections.morko[target]) {
    throw new Error(`no package manager asset for ${target}`);
  }
}

const manifest = {
  version,
  commit,
  channel,
  generatedAt: new Date().toISOString(),
  assets: sections.marran,
  morko: sections.morko,
};
fs.writeFileSync(
  path.join(directory, 'server-manifest.json'),
  `${JSON.stringify(manifest, null, 2)}\n`,
);
console.log(JSON.stringify(manifest, null, 2));
