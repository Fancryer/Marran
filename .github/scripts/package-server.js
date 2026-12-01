'use strict';

// Pack one platform's marran-exe as a reproducible gzip asset and write the
// metadata the manifest job merges.  Node's own gzip and SHA-256 keep the
// workflow identical on Linux, macOS and Windows.

const crypto = require('crypto');
const fs = require('fs');
const path = require('path');
const zlib = require('zlib');

const [target, executable, output] = process.argv.slice(2);
if (!target || !executable || !output) {
  console.error('usage: package-server.js <target> <executable> <output-directory>');
  process.exit(2);
}
if (!fs.existsSync(executable)) {
  console.error(`no executable at ${executable}`);
  process.exit(1);
}

const file = `marran-exe-${target}.gz`;
const archive = zlib.gzipSync(fs.readFileSync(executable), { level: 9 });
fs.mkdirSync(output, { recursive: true });
fs.writeFileSync(path.join(output, file), archive);

const metadata = {
  target,
  file,
  sha256: crypto.createHash('sha256').update(archive).digest('hex'),
  size: archive.length,
};
fs.writeFileSync(
  path.join(output, `${target}.json`),
  `${JSON.stringify(metadata, null, 2)}\n`,
);
console.log(JSON.stringify(metadata));
