# Developing the Av extension

This file is for contributors; the Marketplace overview is `README.md`.

## Building

Node.js 22 or newer is required by the current `@vscode/vsce`.

```sh
cd editors/av
npm install
npm run package
```

This writes a `.vsix` file.

## Publishing

The extension publishes through the same [Trusted
Publishing](https://code.visualstudio.com/api/working-with-extensions/publishing-extension#publish-with-github-actions-and-trusted-publishing)
workflow as the Mårran extension: `.github/workflows/publish-vscode.yml` runs
from the `Fancryer` publisher policy and selects this directory for `av-v*`
tags.  Tag the release commit whose `editors/av/package.json` version matches
the tag:

```sh
git tag av-v0.1.1
git push origin av-v0.1.1
```

The workflow verifies the tag against `package.json`, installs the locked
dependencies and runs `vsce publish --oidc`.  Alternatively, `npm run package`
writes a `.vsix` file that can be uploaded through **New extension** or
**Update** on the publisher management page.
