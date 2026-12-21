# Installation

This chapter installs the compiler, checks that it runs, and connects it to
the editor.  You can either download a released server or build the compiler
from source; both produce the same `marran-exe`.

There is no command called `marran`.  The executable is **`marran-exe`**; the
editor extension and every command below use that name.

## 1. What you need

| Platform | Prebuilt server | Notes |
|---|---|---|
| Linux x86-64 | `linux-x64` | built on Ubuntu 22.04; needs glibc 2.35 or newer and `libgmp10` |
| Linux ARM64 | `linux-arm64` | same glibc and `libgmp` requirements |
| macOS Intel | `darwin-x64` | unsigned build; see the macOS note below |
| macOS Apple silicon | `darwin-arm64` | unsigned build |
| Windows 10/11 x64 | `win32-x64` | 64-bit Windows only |

For the source build you need [Stack](https://docs.haskellstack.org/) and the
GHC version pinned in `stack.yaml` (9.12.4 at the time of writing).  Stack
downloads GHC itself.

The VS Code extension needs VS Code 1.82 or newer.

## 2. Install a released server

Every compiler release attaches one compressed executable per platform and a
`server-manifest.json` that lists the files and their SHA-256 checksums.  Pick
the asset for your platform from the
[release page](https://github.com/Fancryer/Marran/releases) and unpack it.

Linux x86-64:

```marr-sh
curl -fLO https://github.com/Fancryer/Marran/releases/download/v0.2.9.9/marran-exe-linux-x64.gz
gunzip marran-exe-linux-x64.gz
chmod +x marran-exe-linux-x64
mv marran-exe-linux-x64 marran-exe
./marran-exe --version
```

The last command prints the compiler version:

```text
marran-exe 0.2.9.9
```

On macOS the commands are the same with `darwin-arm64` or `darwin-x64` in
place of `linux-x64`.  The released binaries are not signed or notarized; if
Gatekeeper refuses to start one, remove the quarantine attribute after you
have checked the checksum:

```marr-sh
xattr -d com.apple.quarantine marran-exe
```

On Windows, download `marran-exe-win32-x64.gz`, decompress it with a gzip tool
(for example `gzip -d` from Git for Windows or 7-Zip), and rename the result to
`marran-exe.exe`.  The extension can install the server for you, so a manual
download is only needed for the command line.

Put `marran-exe` somewhere on `PATH` if you want to run it from any directory.

From `0.2.9.4` on, every release also carries the package manager, one archive
per platform next to the compiler's, unpacked the same way.
`morko` runs the compiler as a child process, so it finds it on `PATH` as
`marran` or `marran-exe`:

```marr-sh
curl -fLO https://github.com/Fancryer/Marran/releases/download/v0.2.9.9/morko-exe-linux-x64.gz
gunzip morko-exe-linux-x64.gz
chmod +x morko-exe-linux-x64
mv morko-exe-linux-x64 morko
morko --version
```

This prints `morko 0.2.9.9`: the number is the compiler's, because the two are
released together.  The manifest lists the second binary in its `morko`
section, with the same `url`, `sha256` and `size` fields as `assets`.  What the
package manager does is described in [Packages and `morko`](../morko.md).

## 3. Check the download

The manifest contains the SHA-256 of every archive.  The editor extension
checks it automatically; check it yourself after a manual download:

```marr-sh
curl -fsSLO https://github.com/Fancryer/Marran/releases/download/v0.2.9.9/server-manifest.json
sha=$(jq -r '.assets["linux-x64"].sha256' server-manifest.json)
echo "$sha  marran-exe-linux-x64.gz" | sha256sum -c -
```

On macOS use `shasum -a 256 -c -` instead of `sha256sum -c -`.  On Windows,
`Get-FileHash -Algorithm SHA256 marran-exe-win32-x64.gz` prints the same
value.

The manifest also names the channel (`stable` or `nightly`), the commit and
the version, so a bug report can quote exactly which server was running.

## 4. Build from source

```marr-sh
git clone https://github.com/Fancryer/Marran.git
cd Marran
stack build
stack exec marran-exe -- --version
```

`stack build` builds the library and the executable; `stack exec` runs the
copy inside the project's `.stack-work`.  To install that copy into Stack's
local binary directory:

```marr-sh
stack install
```

Run the test suite before trusting a local build:

```marr-sh
stack test
```

This runs the Hspec suites and every bundled example program.  The suite is
the same one the release workflow runs on Linux.

## 5. Install the editor extension

Install **Mårran Language Support** from the Marketplace, or from a terminal:

```marr-sh
code --install-extension Fancryer.marr
```

The extension starts `marran-exe lsp` and talks to it over standard
input/output.  On first use it downloads the server for your platform into
VS Code's global storage, checks the archive against the manifest's SHA-256,
and installs it atomically.  When a newer build is available it offers to
restart the server.

The relevant settings are:

| Setting | Default | Meaning |
|---|---|---|
| `marr.serverExecutable` | `marran-exe` | run this executable instead of the managed download; a relative name is looked up on `PATH` |
| `marr.serverArguments` | `["lsp"]` | arguments passed to the server |
| `marr.serverChannel` | `stable` | `stable` follows compiler releases; `nightly` follows the rolling development build |
| `marr.serverAutoUpdate` | `true` | download the managed server and check for updates |

Setting `marr.serverExecutable` turns the managed download off.  That is the
right choice when you built the compiler yourself:

```json
{
  "marr.serverExecutable": "/home/you/.local/bin/marran-exe"
}
```

If no managed server and no configured executable are available, the
extension falls back to `marran-exe` on `PATH`.

## 6. Troubleshooting

**`marran-exe: command not found`.**  The directory with the executable is not
on `PATH`.  Add it, or set `marr.serverExecutable` to the full path.

**The extension cannot download a server.**  The `stable` channel reads the
newest compiler release; if the release has no server assets yet, install a
server manually or switch `marr.serverChannel` to `nightly`.  Check that the
machine can reach `github.com` and `objects.githubusercontent.com`.

**The Linux server does not start.**  The prebuilt executable needs glibc
2.35 or newer (Ubuntu 22.04 and later) and `libgmp10`.  On an older
distribution, build from source on that machine.

**macOS refuses to run the server.**  The released binaries are unsigned.
Check the SHA-256, then remove the quarantine attribute as shown above.

**The server starts but the editor shows no diagnostics.**  Run
`marran-exe lsp` by hand and check that it stays open waiting for JSON-RPC on
stdin.  The extension's **Mårran** output channel and
**Developer: Show Logs → Extension Host** contain the client's side of the
conversation.
