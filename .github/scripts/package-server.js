'use strict';

// Pack one platform's executables as reproducible gzip assets and write the
// metadata the manifest job merges.  Node's own gzip and SHA-256 keep the
// workflow identical on Linux, macOS and Windows.
//
// The release carries two binaries of one version (design D10): the compiler
// `marran-exe` and the package manager `morko-exe`.  The asset keeps the name
// the executable has, so `marran-exe-linux-x64.gz` unpacks to `marran-exe`;
// the metadata says which of the two it is.

const crypto = require('crypto');
const fs = require('fs');
const path = require('path');
const zlib = require('zlib');

const [target, output, ...executables] = process.argv.slice(2);
if (!target || !output || executables.length === 0) {
  console.error(
    'usage: package-server.js <target> <output-directory> <executable>...',
  );
  process.exit(2);
}

const written = [];
for (const executable of executables) {
  if (!fs.existsSync(executable)) {
    console.error(`no executable at ${executable}`);
    process.exit(1);
  }

  const base = path.basename(executable).replace(/\.exe$/, '');
  const kind = base.replace(/-exe$/, '');
  const file = `${base}-${target}.gz`;
  const archive = zlib.gzipSync(fs.readFileSync(executable), { level: 9 });
  fs.mkdirSync(output, { recursive: true });
  fs.writeFileSync(path.join(output, file), archive);

  const metadata = {
    target,
    kind,
    file,
    sha256: crypto.createHash('sha256').update(archive).digest('hex'),
    size: archive.length,
  };
  fs.writeFileSync(
    path.join(output, `${target}-${kind}.json`),
    `${JSON.stringify(metadata, null, 2)}\n`,
  );
  written.push(metadata);
}

console.log(JSON.stringify(written, null, 2));
