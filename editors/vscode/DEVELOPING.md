# Developing the Mårran extension

This file is for contributors; the Marketplace overview is `README.md`.

## Building

Node.js 22 or newer is required by the current `@vscode/vsce`.

```sh
cd editors/vscode
npm install
npm run package
```

This writes a `.vsix` file.

## Publishing

Marketplace personal access tokens are retired on 1 December 2026. This
extension publishes through [Trusted
Publishing](https://code.visualstudio.com/api/working-with-extensions/publishing-extension#publish-with-github-actions-and-trusted-publishing):
GitHub Actions exchanges a short-lived OpenID Connect token for a Marketplace
session, so no long-lived secret is stored.

The workflow is `.github/workflows/publish-vscode.yml`. Configure the policy
once on the [publisher management page](https://marketplace.visualstudio.com/manage):

- open the `Fancryer` publisher and select **Trusted Publishing**;
- create a policy with repository owner `Fancryer`, repository `Marran`,
  workflow `publish-vscode.yml`, and an empty environment.

Then tag the release commit whose `editors/vscode/package.json` version matches
the tag:

```sh
git tag vscode-v0.1.6
git push origin vscode-v0.1.6
```

The tag starts the workflow, which verifies the tag against `package.json`,
installs the locked dependencies, and runs `vsce publish --oidc`. The same
workflow publishes the Av extension from `editors/av` for `av-v*` tags. The
workflow can also be started from the Actions tab after it reaches the default
branch.

Alternatively, `npm run package` writes a `.vsix` file that you can upload
through **New extension** or **Update** on the publisher management page. This
needs no token at all and is the quickest way to publish the first version.

## Development

Run `npm install` once, then `npm run build`. The extension entry point is the
bundled `dist/extension.js`, and `npm run package` rebuilds it through the
`vscode:prepublish` script.

Open this directory in VS Code and press <kbd>F5</kbd> to start an Extension
Development Host. Open the project folder in the new window. Set
`marr.serverExecutable` to the `marran-exe` you built to test the local server
instead of the managed download.
